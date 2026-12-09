## broom tidiers and a self-contained fit report.
##
## The tidiers are plain functions here and are registered against broom's
## generics when broom is loaded, so broom stays a suggestion rather than a
## dependency and the functions still work without it.

## One row per item parameter, with the standard error and a Wald interval.
##
## `conf.int` costs a call to itemInformation(); with `method = "profile"` that
## is free, and with "hessian" it is two objective evaluations per parameter.
#' Tidy the item parameters
#'
#' One row per item parameter, with a standard error and Wald interval when
#' asked. Standard errors are carried onto the reported parameter scale by the
#' delta method, since discrimination is estimated as a softplus pre-image and
#' the asymptotes as logits; a signed loading (`signedLoadings` in [fitIRT()])
#' is estimated as itself and needs none. On a fit with signed loadings every
#' free cross-loading also gets a row, term `A_<scale>`, whose standard error
#' comes from the exact covariance (`method = "exact"`). A parameter fixed
#' through `itemDat` is not estimated, so its standard error and interval are
#' `NA`. Registered against `broom::tidy()` when broom is installed.
#'
#' @param x A fitted object from [fitIRT()].
#' @param conf.int Logical. Compute standard errors and intervals.
#' @param conf.level Numeric. Interval coverage.
#' @param method Character. Passed to [itemInformation()]. By default
#'   `"exact"` when the fit's convergence certificate kept the exact
#'   covariance, which costs nothing, and `"profile"` otherwise.
#' @param cores Integer. Cores for the information calculation.
#' @param ... Unused.
#'
#' @return A data frame of item, term and estimate and, when requested,
#'   standard error and interval.
#'
#' @examples
#' set.seed(1)
#' sim <- simIRT(Nsubs = 300, Nitems = 15, NitemsAnswered = 15, ASD = .2, BSD = 1,
#'   logitCMean = -20, logitCSD = 0)
#' fit <- fitIRT(sim$dat, pl = 2, cores = 1, verbose = 0)
#' head(tidyIRT(fit, conf.int = TRUE))
#' @export
tidyIRT <- function(x, conf.int = FALSE, conf.level = 0.95,
                    method = if(is.null(x$laplaceStatus$certificate$covariance$items))
                      "profile" else "exact",
                    cores = 1L, ...){
  bigIRT_local_threads(cores)
  ip <- as.data.frame(x$itemPars)
  if(!nrow(ip)) stop("This fit carries no item parameters.")
  ## A two-parameter fit still carries C and D columns, pinned at 0 and 1.
  ## Emitting a row per item for a parameter that was never estimated is noise,
  ## and it arrives with no standard error, so drop those blocks.
  blocks <- intersect(c("A", "B", "C", "D"), names(ip))
  estimated <- function(b){
    v <- as.numeric(ip[[b]]); v <- v[is.finite(v)]
    if(!length(v)) return(FALSE)
    switch(b, C = any(abs(v) > 1e-8), D = any(abs(v - 1) > 1e-8), TRUE)
  }
  blocks <- blocks[vapply(blocks, estimated, logical(1))]
  if(!length(blocks)) stop("This fit has no estimated item parameters to report.")
  item <- if("Item" %in% names(ip)) as.character(ip$Item) else as.character(seq_len(nrow(ip)))
  out <- do.call(rbind, lapply(blocks, function(b) data.frame(
    item = item, term = b, estimate = as.numeric(ip[[b]]),
    stringsAsFactors = FALSE)))
  ## Signed loadings (fitIRT's signedLoadings) take the identity link, so
  ## their reported value is the free parameter itself and may be negative.
  ## The primary loading stays in the "A" rows; on a fit with any signed
  ## loading, every free cross-loading gets a row of its own as well, term
  ## "A_<scale>", since it is a parameter of interest there and the A column
  ## carries only the item's own scale. Fits without signed loadings get no
  ## cross-loading rows.
  sdat <- x$prepared
  signed_mat <- if(!is.null(sdat)) bigIRT_signed_loading_matrix(sdat) else NULL
  signed_row <- rep(FALSE, nrow(out))
  cross <- NULL
  if(!is.null(signed_mat) && "A" %in% blocks){
    ni <- as.integer(sdat$Nitems); K <- as.integer(sdat$Nscales)
    own <- as.integer(sdat$scale)[match(seq_len(ni), as.integer(sdat$item))]
    signed_row[out$term == "A"] <- signed_mat[cbind(seq_len(ni), own)]
    free <- matrix(as.integer(sdat$fixedAlog) == 0L, ni, K, byrow = TRUE)
    is_cross <- free; is_cross[cbind(seq_len(ni), own)] <- FALSE
    Amat <- as.matrix(x$pars$A)
    if(any(is_cross) && nrow(Amat) == ni && ncol(Amat) == K){
      jk <- which(is_cross, arr.ind = TRUE)
      jk <- jk[order(jk[, 2], jk[, 1]), , drop = FALSE]
      snames <- colnames(Amat); if(is.null(snames)) snames <- as.character(seq_len(K))
      cross <- data.frame(item = item[jk[, 1]], term = paste0("A_", snames[jk[, 2]]),
        estimate = Amat[jk], stringsAsFactors = FALSE)
      cross$std.error <- NA_real_
      cross_signed <- signed_mat[jk]
    }
  }
  out$std.error <- NA_real_
  ## Standard errors are only computed when asked for. They need either the
  ## exact covariance the convergence certificate keeps -- read without any
  ## internals, and present on a default fit -- or the prepared internals to
  ## compute a covariance afresh. Returning a column of NAs without saying why
  ## is the same trap as a column of zeros: the caller reads the name, not the
  ## values, so say why.
  can_se <- !is.null(x$internals) || (identical(method, "exact") &&
    !is.null(x$laplaceStatus$certificate$covariance$items))
  if(isTRUE(conf.int) && !can_se)
    warning("No standard errors: this fit kept no exact covariance and carries ",
      "no prepared data to compute one. Refit with `keepInternals = TRUE`.", call. = FALSE)
  if(!isTRUE(conf.int))
    message("`std.error` is NA: call tidyIRT(conf.int = TRUE) to compute ",
      "standard errors and intervals.")
  info <- if(isTRUE(conf.int) && can_se)
    tryCatch(itemInformation(x, cores = cores, method = method),
      error = function(e) { warning("Standard errors could not be computed: ",
        conditionMessage(e), call. = FALSE); NULL }) else NULL
  if(!is.null(info)){
    ## itemInformation works on the free parameters, which are not the
    ## parameters reported here: discrimination is estimated as the softplus
    ## pre-image of A, and the asymptotes as logits scaled to their half of
    ## the unit interval (cfunc/dfunc, R/links.R): C = logistic(z)/2 is the
    ## guessing asymptote, bounded to [0, .5], and D = logistic(z)/2 + .5 is
    ## the slipping one, bounded to [.5, 1]. Putting those standard errors
    ## beside A, C or D unchanged would be a units error, and a quiet one, so
    ## carry them across by the delta method:
    ##   A = softplus(z),  dA/dz = logistic(z) = A' where A' is sigmoid
    ##   C = logistic(z)/2,       dC/dz = C (1 - 2C)
    ##   D = logistic(z)/2 + .5,  dD/dz = (2D - 1)(1 - D)
    ## bigIRT_dc_dx()/bigIRT_dd_dx() (R/inference.R) derive and use the same
    ## two factors for the item-information block itself; using them here
    ## keeps the two in step. The plain logistic factors C(1-C) and D(1-D)
    ## would overstate the C and D standard errors by (1-C)/(1-2C) and
    ## D/(2D-1) respectively.
    ## Difficulty is estimated directly and needs no transform.
    for(b in intersect(blocks, info$active)){
      sel <- out$term == b
      se_b <- info$se[, b]
      est_b <- as.numeric(ip[[b]])
      jac <- switch(b,
        B = rep(1, length(est_b)),
        ## softplus'(z) = logistic(z) = 1 - exp(-A); a signed loading is z
        ## itself, so its Jacobian is one.
        A = ifelse(signed_row[sel], 1, 1 - exp(-pmax(est_b, 0))),
        C = bigIRT_dc_dx(est_b),
        D = bigIRT_dd_dx(est_b),
        rep(1, length(est_b)))
      out$std.error[sel] <- se_b * abs(jac)
    }
    ## Cross-loadings, from the per-loading errors itemInformation(method =
    ## "exact") carries on fits with signed loadings; the same two Jacobians.
    if(!is.null(cross) && !is.null(info$se_loadings)){
      se_c <- info$se_loadings[jk]
      cross$std.error <- se_c * ifelse(cross_signed, 1, 1 - exp(-pmax(cross$estimate, 0)))
    }
    ## With cross-loadings free there is more than one loading per item and no
    ## per-item A block, so on such a fit the primary loading's error comes
    ## from the same per-loading errors, when they were kept.
    if(!is.null(signed_mat) && "A" %in% blocks && !("A" %in% info$active) &&
       !is.null(info$se_loadings)){
      sel <- out$term == "A"
      out$std.error[sel] <- info$se_loadings[cbind(seq_len(ni), own)] *
        ifelse(signed_row[sel], 1, 1 - exp(-pmax(as.numeric(ip$A), 0)))
    }
    z <- stats::qnorm(1 - (1 - conf.level) / 2)
    if(!is.null(cross)){
      cross$conf.low <- cross$estimate - z * cross$std.error
      cross$conf.high <- cross$estimate + z * cross$std.error
      cross$conf.low[!cross_signed] <- pmax(cross$conf.low[!cross_signed], 0)
    }
    out$conf.low <- out$estimate - z * out$std.error
    out$conf.high <- out$estimate + z * out$std.error
    ## A and the asymptotes are bounded, so a symmetric interval can escape;
    ## clip rather than print an impossible bound. A signed loading is not.
    bnd <- out$term %in% c("A") & !signed_row
    out$conf.low[bnd] <- pmax(out$conf.low[bnd], 0)
    bnd <- out$term %in% c("C", "D")
    out$conf.low[bnd] <- pmax(out$conf.low[bnd], 0)
    out$conf.high[bnd] <- pmin(out$conf.high[bnd], 1)
    attr(out, "se_scale") <- "natural scale, delta method from the free parameters"
  }
  out <- out[order(match(out$term, blocks), out$item), ]
  if(!is.null(cross)){
    if(is.null(out$conf.low) && !is.null(cross$conf.low)) cross$conf.low <- cross$conf.high <- NULL
    if(!is.null(out$conf.low) && is.null(cross$conf.low)) cross$conf.low <- cross$conf.high <- NA_real_
    se_scale <- attr(out, "se_scale")
    out <- rbind(out, cross[, names(out)])
    attr(out, "se_scale") <- se_scale
  }
  out
}

## One row of model-level summary.
#' One-row model summary
#'
#' Registered against `broom::glance()` when broom is installed.
#'
#' @param x A fitted object from [fitIRT()].
#' @param ... Unused.
#'
#' @return A one-row data frame of backend, log-likelihood, degrees of freedom,
#'   AIC, BIC, sample sizes, convergence, reliability and held-out log loss.
#'
#' @noRd
glanceIRT <- function(x, ...){
  st <- x$laplaceStatus
  ll <- tryCatch(logLik(x), error = function(e) NULL)
  rel <- tryCatch(reliability(x), error = function(e) NULL)
  ho <- tryCatch(heldoutResponseMetrics(x), error = function(e) NULL)
  data.frame(
    backend = x$backend %||% NA_character_,
    logLik = if(!is.null(ll)) as.numeric(ll) else NA_real_,
    df = if(!is.null(ll)) as.numeric(attr(ll, "df")) else NA_real_,
    ## From the one logLik() above: AIC(x) and BIC(x) would each call it
    ## again, and its effective df can cost an itemInformation() pass.
    AIC = if(!is.null(ll)) stats::AIC(ll) else NA_real_,
    BIC = if(!is.null(ll)) stats::BIC(ll) else NA_real_,
    nobs_persons = as.integer(x$prepared$Nsubs),
    nobs_responses = as.integer(x$prepared$Nobs),
    nitems = as.integer(x$prepared$Nitems),
    ndim = as.integer(x$prepared$Nscales),
    converged = isTRUE(st$converged),
    termination = st$reason %||% NA_character_,
    reliability = if(!is.null(rel)) rel$empirical[1] else NA_real_,
    heldout_log_loss = if(!is.null(ho)) ho$log_loss else NA_real_,
    stringsAsFactors = FALSE)
}

## One row per response, with the fitted probability and residuals.
##
## Returned in the order the data were supplied, which is what a caller who
## wants to bind these back onto their own data frame needs.
#' Per-response fitted values and residuals
#'
#' Returned in the order the data were supplied, so the result can be bound
#' back onto the caller's own data frame. Registered against `broom::augment()`
#' when broom is installed.
#'
#' @param x A fitted object from [fitIRT()].
#' @param ... Unused.
#'
#' @return A data frame of row index, observed response, fitted probability,
#'   training flag, residual and standardised residual.
#'
#' @noRd
augmentIRT <- function(x, ...){
  sdat <- x$prepared
  ord <- x$pars$originalRow
  if(is.null(ord)) stop("This fit carries no row mapping.")
  n <- length(x$pars$pcorrect)
  y <- rep(NA_real_, n); y[ord] <- as.numeric(sdat$score)
  train <- rep(NA, n); train[ord] <- as.integer(sdat$trainingLogical) == 1L
  p <- as.numeric(x$pars$pcorrect)
  out <- data.frame(.row = seq_len(n), .observed = y, .fitted = p,
    .training = train, stringsAsFactors = FALSE)
  out$.resid <- out$.observed - out$.fitted
  ## Standardised (Pearson) residual for a Bernoulli response.
  out$.std.resid <- out$.resid / sqrt(pmax(p * (1 - p), 1e-12))
  out
}

## broom's generics take these methods by delayed registration in NAMESPACE
## (S3method(broom::tidy, bigIRT_fit, tidyIRT)), which R makes when broom is
## loaded.

## Render a self-contained HTML report for a fit.
##
## Everything in it comes from the functions above, so the report is a
## convenience rather than a separate implementation; if a number looks wrong
## here it is wrong in the function that produced it.
#' Render a model report
#'
#' A self-contained HTML report: convergence, the item table, information and
#' reliability, person and item coverage, item fit, the worst-fitting response
#' curves, and held-out performance. Everything in it comes from the exported
#' functions, so it is a convenience rather than a second implementation.
#'
#' @param fit A fitted object from [fitIRT()], fitted with
#'   `keepInternals = TRUE`.
#' @param file Character. Output path.
#' @param title Character. Report title.
#' @param method Character. Passed to [itemInformation()].
#' @param max_icc Integer. Worst-fitting items to draw curves for.
#' @param cores Integer. Cores for the information calculation.
#' @param quiet Logical. Passed to `rmarkdown::render()`.
#'
#' @return The output path, invisibly.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("rmarkdown", quietly = TRUE) && rmarkdown::pandoc_available()) {
#' set.seed(1)
#' sim <- simIRT(Nsubs = 300, Nitems = 15, NitemsAnswered = 15, ASD = .2, BSD = 1,
#'   logitCMean = -20, logitCSD = 0)
#' fit <- fitIRT(sim$dat, pl = 2, cores = 1, verbose = 0)
#' reportIRT(fit, file = tempfile(fileext = ".html"))
#' }
#' }
#' @export
reportIRT <- function(fit, file = "bigIRT-report.html", title = "bigIRT model report",
                      method = "profile", max_icc = 9L, cores = 1L, quiet = TRUE){
  bigIRT_local_threads(cores)
  if(!requireNamespace("rmarkdown", quietly = TRUE))
    stop("reportIRT needs the 'rmarkdown' package. install.packages('rmarkdown')")
  ## pandoc is on the path inside RStudio but usually not for Rscript, and its
  ## absence is the most likely reason this fails. Look where it normally lives
  ## before giving up.
  if(!rmarkdown::pandoc_available()){
    cand <- Sys.glob(c(
      file.path(Sys.getenv("RSTUDIO_PANDOC"), "pandoc*"),
      "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools/pandoc*",
      "C:/Program Files/RStudio/bin/pandoc/pandoc*",
      "/usr/lib/rstudio/bin/quarto/bin/tools/pandoc",
      "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/pandoc"))
    cand <- cand[file.exists(cand)]
    if(length(cand)) Sys.setenv(RSTUDIO_PANDOC = dirname(cand[[1]]))
  }
  if(!rmarkdown::pandoc_available())
    stop("reportIRT needs pandoc, which was not found. Install pandoc, or set ",
      "RSTUDIO_PANDOC to the directory holding it.")
  tpl <- system.file("rmd", "report.Rmd", package = "bigIRT")
  if(!nzchar(tpl)) stop("The report template is missing from the installed package.")
  file <- normalizePath(file, mustWork = FALSE)
  rmarkdown::render(tpl, output_file = basename(file), output_dir = dirname(file),
    params = list(fit = fit, title = title, method = method,
                  max_icc = max_icc, cores = cores),
    intermediates_dir = tempdir(),
    envir = new.env(parent = asNamespace("bigIRT")), quiet = isTRUE(quiet))
  message("wrote ", file)
  invisible(file)
}
