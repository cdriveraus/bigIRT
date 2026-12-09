## fitIRT(): the arguments checked and resolved, the data prepared
## (R/prepare.R), the estimator run (R/laplaceFit.R), and the fitted object
## assembled with its convergence status. The parameter links are in
## R/links.R, the fit's methods in R/fitMethods.R.

## A call that keeps names, expressions and short atomic settings as written
## and replaces every other argument value -- data, a fit, a long vector such
## as trainingRows -- by a placeholder symbol naming its class.
bigIRT_lean_call <- function(cl, max_length = 50L){
  ## Under do.call() the function itself, not its name, heads the call.
  if(!is.name(cl[[1L]])) cl[[1L]] <- as.name("fitIRT")
  for(i in seq_along(cl)[-1L]){
    v <- cl[[i]]
    keep <- is.null(v) || is.name(v) || is.call(v) || (is.atomic(v) && is.null(dim(v)) && length(v) <= max_length)
    if(!keep) cl[[i]] <- as.name(sprintf("<%s>", class(v)[1L]))
  }
  cl
}

## The user's labels in the order of fitIRT's sequential integers, from one of
## its index tables (columns `original` and `new`).
bigIRT_index_labels <- function(index){
  out <- character(max(c(0L, as.integer(index$new))))
  out[as.integer(index$new)] <- as.character(index$original)
  out
}

a_matrix_to_vector <- function(x){
  as.array(as.vector(t(as.matrix(x))))
}

## fitIRT's abilityBetaMap as the internal map: one integer per entry of the
## Nscales x NpersonPreds coefficient matrix, column major, 0 for an entry
## held at zero and equal positive numbers for entries sharing a coefficient,
## numbered densely in order of first appearance. NULL when every entry is
## its own coefficient (no map, or one that changes nothing). Rows and columns
## are aligned by name to the internal scale order and the predictors; an
## entry the matrix does not name is free.
bigIRT_ability_beta_map_input <- function(m, scaleNames, predNames){
  if(is.null(m)) return(NULL)
  K <- length(scaleNames); P <- length(predNames)
  if(P == 0L) return(NULL)
  m <- as.matrix(m)
  if(is.null(rownames(m)) || is.null(colnames(m)))
    stop("abilityBetaMap needs row names (the scales) and column names (the person predictors).", call. = FALSE)
  bad <- c(setdiff(rownames(m), scaleNames), setdiff(colnames(m), predNames))
  if(length(bad)) stop("abilityBetaMap names unknown scales or person predictors: ",
    paste(bad, collapse = ", "), call. = FALSE)
  if(anyNA(m) || any(m < 0 | m != round(m)))
    stop("abilityBetaMap entries must be 0 (held at zero) or positive whole numbers (equal ones share a coefficient).",
      call. = FALSE)
  full <- matrix(NA_real_, K, P)
  full[match(rownames(m), scaleNames), match(colnames(m), predNames)] <- m
  given <- full[!is.na(full) & full > 0]
  nxt <- if(length(given)) max(given) else 0
  na <- which(is.na(full)); full[na] <- nxt + seq_along(na)
  v <- as.integer(full); pos <- v > 0L
  v[pos] <- match(v[pos], unique(v[pos]))
  if(identical(v, seq_along(v))) return(NULL)
  v
}

## fitIRT's signedLoadings as an Nitems x Nscales logical matrix: TRUE where a
## free loading takes the identity link rather than softplus. `fixed` is the
## final fixed/free pattern, `itemScale` each item's own scale index, and the
## names align a user matrix exactly as `loadings` is aligned.
bigIRT_resolve_signed_loadings <- function(signedLoadings, fixed, itemScale,
                                           itemNames, scaleNames){
  Nitems <- nrow(fixed); Nscales <- ncol(fixed)
  out <- matrix(FALSE, Nitems, Nscales)
  if(is.null(signedLoadings) || isFALSE(signedLoadings)) return(out)
  if(is.character(signedLoadings)){
    if(!identical(signedLoadings, "cross"))
      stop("signedLoadings must be NULL, FALSE, \"cross\", or a logical Nitems x Nscales matrix.",
        call. = FALSE)
    out[,] <- !fixed
    out[cbind(seq_len(Nitems), itemScale)] <- FALSE
    if(!any(out))
      warning("signedLoadings = \"cross\" found no free cross-loadings, so nothing is signed. ",
        "Cross-loadings are free where `loadings` has NA off the item's own scale.", call. = FALSE)
    return(out)
  }
  m <- as.matrix(signedLoadings)
  if(!is.logical(m) || length(dim(m)) != 2L)
    stop("signedLoadings must be NULL, FALSE, \"cross\", or a logical Nitems x Nscales matrix.",
      call. = FALSE)
  if(nrow(m) != Nitems || ncol(m) != Nscales)
    stop("`signedLoadings` must have dimensions Nitems x Nscales after indexing.", call. = FALSE)
  if(!is.null(rownames(m))){
    rowMap <- match(itemNames, rownames(m))
    if(any(is.na(rowMap))) stop("Could not align `signedLoadings` row names to items.", call. = FALSE)
    m <- m[rowMap,, drop = FALSE]
  }
  if(!is.null(colnames(m))){
    colMap <- match(scaleNames, colnames(m))
    if(any(is.na(colMap))) stop("Could not align `signedLoadings` column names to scales.", call. = FALSE)
    m <- m[, colMap, drop = FALSE]
  }
  if(anyNA(m)) stop("`signedLoadings` must be TRUE or FALSE in every cell.", call. = FALSE)
  if(any(m & fixed)){
    bad <- which(m & fixed, arr.ind = TRUE)[1, ]
    stop(sprintf(paste0("`signedLoadings` marks a fixed loading as signed (item %s, scale %s, ",
      "and %d in all). Only a free loading has a link to choose."),
      itemNames[bad[1]], scaleNames[bad[2]], sum(m & fixed)), call. = FALSE)
  }
  dimnames(m) <- NULL
  m
}

## The warning a fit ends with when it stopped short, or NULL.
bigIRT_fit_stop_message <- function(status, backend){
  failed_modes <- isTRUE(status$person_mode_failures > 0L)
  if(!(isTRUE(status$iteration_limit) || failed_modes ||
       isTRUE(status$numerical_failure) || isTRUE(status$stalled))) return(NULL)
  what <- if(isTRUE(status$iteration_limit)) "the iteration limit"
    else if(isTRUE(status$stalled)) sprintf(
      "no further progress (%s) while the scaled gradient was still %.1e%s",
      as.character(status$reason), as.numeric(status$last_item_grad_scaled),
      if(isTRUE(status$block_imbalance))
        "; most of it in a very small parameter block, so see checkConvergence()"
      else "")
    else if(isTRUE(status$numerical_failure)) "a non-finite objective or gradient"
    else "person-mode failures"
  modes <- if(!failed_modes) ""
    else if(identical(what, "person-mode failures")) sprintf(" (%d unresolved)", status$person_mode_failures)
    else sprintf(", and %d unresolved person modes", status$person_mode_failures)
  sprintf("%s stopped with %s%s.", backend, what, modes)
}

## The convergence verdict's last ingredients: iteration limit, failed person
## modes, a non-finite objective, and a stop short of the target that none of
## those explains. A run-off item is the likelier cause of failed modes, so
## "diverged" stands as the reason.
bigIRT_fit_status_finalise <- function(status, posterior_converged, logLik, covariance_retained){
  status$iteration_limit <- identical(as.character(status$optimizer_terminate), "max_iter")
  status$person_mode_failures <- if(!is.null(posterior_converged))
    sum(!posterior_converged) else NA_integer_
  status$numerical_failure <- !is.finite(logLik) ||
    (!is.null(status$last_item_grad_norm) && !is.finite(status$last_item_grad_norm))
  if(!isTRUE(status$converged) && isTRUE(status$person_mode_failures > 0L) &&
     !identical(status$reason, "diverged"))
    status$reason <- "person_mode_failures"
  if(isTRUE(status$numerical_failure)) status$reason <- "numerical_failure"
  status$covariance_retained <- covariance_retained
  ## A tolerance stop short of the gradient target is the loudest case there
  ## is -- the optimiser gave up while the gradient was still large -- unless
  ## a certificate that reached a verdict, or a run-off item, has said so in
  ## its own terms.
  status$stalled <- !isTRUE(status$converged) && !isTRUE(status$iteration_limit) &&
    !isTRUE(status$numerical_failure) && !isTRUE(status$person_mode_failures > 0L) &&
    is.na(bigIRT_certificate_converged(status$certificate$status)) &&
    is.null(status$diverged)
  status
}

## Every warning and message a fit ends with, from its finished status.
bigIRT_fit_status_warnings <- function(status, sdat, backend){
  certificate <- status$certificate
  cert_converged <- if(is.null(certificate)) NA else bigIRT_certificate_converged(certificate$status)
  diverged <- status$diverged
  ## The certificate's verdict, in its own words: a gradient means nothing
  ## to anyone reading it, the objective still available does.
  if(isFALSE(cert_converged))
    warning(sprintf("The fit is not certified as converged (%s): %s. See laplaceStatus$certificate.",
      certificate$status, certificate$reason), call. = FALSE)
  ## Without a certificate's verdict the run-off items still say so.
  if(is.na(cert_converged) && !is.null(diverged))
    warning(sprintf(paste0("Item parameters have run off, beyond %s logits per ability SD: %s. ",
      "Their values are arbitrary points on a ray to infinity; ",
      if(isTRUE(as.logical(sdat$dopriors))) "the item priors in force did not prevent it. " else
        "item priors (priors = TRUE) would bound them. ",
      "See laplaceStatus$diverged."), format(bigIRT_runaway_slope(sdat)),
      bigIRT_name_list(paste0("item ", diverged$item, " ", diverged$parameter, " = ",
        bigIRT_format_each(diverged$value)))), call. = FALSE)
  if(identical(certificate$status, "saturated"))
    message("Boundary estimate: ", certificate$reason, ".")
  if((identical(certificate$status, "skipped") && isTRUE(certificate$budget > 0)) ||
     identical(certificate$status, "unknown"))
    message("Convergence was not certified: ", certificate$reason, ".")
  msg <- bigIRT_fit_stop_message(status, backend)
  if(!is.null(msg)) warning(msg, call. = FALSE)
  invisible(NULL)
}

## fitIRT's `...` is there only so that an argument that moved into
## irtControl() or irtPriors() gets an error saying where it went. Anything
## else in it is an unused argument, and an error like any other.
bigIRT_check_dots <- function(dots){
  if(!length(dots)) return(invisible())
  nm <- names(dots)
  if(is.null(nm) || any(!nzchar(nm)))
    stop("fitIRT() was given an unnamed argument it has no place for; ",
      "name every argument after `dat`.", call. = FALSE)
  ## Arguments that are now irtControl(), irtPriors() or `normalise` fields
  ## have no aliases: say where each one is.
  moved <- intersect(nm, names(bigIRT_moved_args))
  if(length(moved))
    stop("fitIRT() arguments moved: ",
      paste(sprintf("%s -> %s", moved, bigIRT_moved_args[moved]), collapse = "; "),
      ". See ?irtControl and ?irtPriors.", call. = FALSE)
  stop(sprintf(ngettext(length(nm), "unused argument: %s", "unused arguments: %s"),
    paste(nm, collapse = ", ")), ". Check the spelling, and that the installed bigIRT ",
    "is recent enough to have it.", call. = FALSE)
}

bigIRT_validate_fit_inputs <- function(dat, score, id, item, scale, pl, controls, trainingRows,
  predictors = character()){
  if(!is.data.frame(dat)) stop("`dat` must be a data frame or data.table.")
  if(!nrow(dat)) stop("`dat` must contain at least one row.")
  required <- unique(c(score, id, item, scale, predictors))
  if(!all(nzchar(required)) || any(!required %in% names(dat)))
    stop("`dat` is missing one or more requested score, id, item, scale, or predictor columns.")
  y <- dat[[score]]
  if(!is.numeric(y) || any(!is.finite(y)) || any(!(y %in% c(0, 1))))
    stop("`score` must be finite numeric binary data (0 or 1).")
  if(length(pl) != 1L || !is.finite(pl) || pl != as.integer(pl) || !(pl %in% 1:4))
    stop("`pl` must be one integer from 1 to 4.")
  bad <- !vapply(controls, function(z) length(z) == 1L && is.finite(z) && z > 0, logical(1))
  if(any(bad)) stop(sprintf("Controls must be finite positive scalars: %s.", paste(names(controls)[bad], collapse = ", ")))
  if(!is.numeric(trainingRows) || !length(trainingRows) || any(!is.finite(trainingRows)) ||
     any(trainingRows != as.integer(trainingRows)) || anyDuplicated(trainingRows) ||
     any(trainingRows < 1L | trainingRows > nrow(dat)))
    stop("`trainingRows` must be a nonempty, unique integer selection in the original input row order.")
  invisible(as.integer(trainingRows))
}

#' Fit a binary item response model
#'
#' Fits 1PL to 4PL models to binary responses in long format, one row per
#' response, in one or more dimensions, with optional covariates on ability and
#' on the item parameters. The person-by-item matrix is never built, so memory
#' and time grow with the number of responses rather than with persons times
#' items.
#'
#' Two estimators are available through `marginalApprox`. Both take the same
#' arguments and return the same kind of object.
#' \describe{
#'   \item{`"laplace"` (default)}{Marginal maximum likelihood, or the marginal
#'   posterior mode when priors are used. Each person's ability is integrated
#'   out by a Laplace approximation, and fits where that approximation is
#'   biased are finished by adaptive quadrature (`refine` in [irtControl()]).}
#'   \item{`"map"`}{The joint posterior mode of item parameters and abilities.
#'   Cheaper, but its latent scale is set by the priors (see Details).}
#' }
#'
#' @param dat A data frame with one row per response.
#' @param score,id,item,scale Column names in `dat`: the response (0 or 1),
#'   the person, the item, and the scale (dimension) the item measures. Without
#'   a scale column the model has one dimension.
#' @param pl Number of item parameters, 1 to 4.
#' @param personDat Abilities to hold fixed: a data frame with the id column
#'   and one column per scale, `NA` where an ability is to be estimated.
#' @param personPreds Column names in `dat` of covariates of ability. They are
#'   matched to responses, so they may vary within a person (age at each
#'   response, for example).
#' @param itemDat Item parameters to hold fixed: a data frame with the item
#'   column and any of `A`, `B`, `C`, `D`, on the scale `fitIRT()` reports (`B`
#'   an intercept). `NA` leaves a value free.
#' @param loadings Item-by-scale matrix of loadings: a number fixes a loading,
#'   `NA` estimates it. Rows and columns are matched to the item and scale
#'   labels by name. By default each item loads on its own scale only.
#' @param loadingsFixed Optional logical item-by-scale matrix saying which
#'   loadings are fixed (`TRUE`) or free (`FALSE`), overriding `loadings`; `NA`
#'   leaves it to `loadings`. Use it to start a free loading at the value given
#'   in `loadings`.
#' @param signedLoadings Which free loadings may be negative. By default every
#'   free loading is positive, which fixes the sign of each dimension but rules
#'   out a negative cross-loading. `"cross"` lets every loading off an item's
#'   own scale take either sign; a logical item-by-scale matrix, matched like
#'   `loadings`, marks single loadings. A signed loading has a normal prior with
#'   mean 0 and SD `irtPriors(Asd)`. Signs do not fix a rotation: with
#'   cross-loadings free in both directions, fix at least \eqn{K(K-1)/2}
#'   loadings at zero, spread over the pairs of dimensions. Needs `pl >= 2`.
#' @param AitemPreds,BitemPreds,CitemPreds,DitemPreds Column names in `dat` of
#'   covariates of the loadings, intercepts, lower asymptotes and upper
#'   asymptotes. Like `personPreds`, they are matched to responses.
#' @param itemSpecificBetas `FALSE` for one coefficient per item covariate,
#'   shared by all items; `TRUE` for one per item.
#' @param AbilityCorr Correlation matrix of the ability prior. A matrix given
#'   here is held fixed unless `estimateAbilityCorr = TRUE`. `NULL` starts from
#'   the identity; see `estimateAbilityCorr`.
#' @param ... Not used. An argument that has moved into [irtControl()] or
#'   [irtPriors()] gives an error saying where it went.
#' @param cores Number of threads. `NULL` uses six, or fewer if fewer CPUs are
#'   available to the process. A larger number is cut to what is available.
#' @param verbose 0 prints nothing; 1 reports the start and end of the fit and
#'   each empirical Bayes round; 2 adds a line per objective evaluation.
#' @param ebayes If `TRUE`, the prior hyperparameters are estimated from the
#'   data (empirical Bayes) over a few refits; see the `ebayes` settings of
#'   [irtControl()]. Off by default because on 3PL and 4PL data the estimated
#'   priors are too narrow, and item intervals then cover far less often than
#'   they should.
#' @param estMeans Which prior means to estimate, from `"ability"`, `"A"`,
#'   `"B"`, `"C"` and `"D"`. By default the item means are estimated and the
#'   ability mean is held at `irtPriors(abilityMean)`, 0. Either the ability
#'   mean or the intercept mean sets the location of the scale, not both: to
#'   estimate the ability mean, add `"ability"` and drop `"B"`.
#' @param priors `TRUE` for the default priors, `FALSE` for none, or
#'   [irtPriors()] to change some of them.
#' @param marginalApprox The estimator, `"laplace"` or `"map"`; see Details.
#' @param estimateAbilityCorr Whether to estimate the correlation between
#'   dimensions. `"auto"` estimates it when it is identified: several
#'   dimensions, each item loading on one of them, the Laplace estimator, and no
#'   `AbilityCorr` given. Otherwise it is held at `AbilityCorr`. With
#'   cross-loadings the correlation trades off against the loadings and cannot
#'   be estimated. The ability SDs stay at `irtPriors(abilitySD)`. The estimate
#'   is `fit$abilityPrior$corr`; report it rather than the correlation of the
#'   ability estimates, which shrinkage biases.
#' @param abilityBetaMap Optional matrix saying which covariate effects on
#'   ability are estimated, with the scales as row names and `personPreds` as
#'   column names. 0 holds an effect at zero, and entries with the same
#'   positive number share one coefficient (an effect common to several
#'   dimensions, for example). Effects the matrix does not name are free.
#' @param startFrom A previous fit to start from. Its estimates are matched to
#'   this model by label (items, dimensions, persons, covariates), and anything
#'   new keeps its default start. It changes the starting point, not the model,
#'   and makes refitting a model with a few terms added much faster.
#' @param keepInternals Keep the prepared data, final parameter state and prior
#'   precision in `fit$internals`. Some post-fit calculations need them, such
#'   as [itemInformation()] when the fit did not store its standard errors.
#'   Off by default because it copies the response data.
#' @param normalise `TRUE` reports the parameters on a latent mean of 0 and SD
#'   of 1 on every dimension, and `list(scale = , mean = )` on other values; see
#'   [normaliseIRT()]. [itemInformation()] refuses a normalised fit, so for
#'   standard errors fit without it and call [normaliseIRT()] afterwards. Under
#'   `marginalApprox = "map"` it warns, because it cannot recover that
#'   estimator's scale.
#' @param control [irtControl()] settings for how the fit is computed.
#' @param dropPerfectScores Drop persons and items whose training responses
#'   are all correct or all wrong. Not needed, since the priors keep their
#'   estimates finite, and not recommended: those responses carry information
#'   about the asymptotes. With `priors = FALSE` an item with all-equal
#'   responses has no finite estimate.
#' @param trainingRows Row numbers of `dat` to estimate from. The other rows
#'   are held out ([heldoutResponseMetrics()]). Every item needs at least one
#'   training response. A person needs none: their posterior is then the
#'   prior, so their ability is what `personPreds` predicts. Holding out whole
#'   persons this way tests whether the covariates predict ability for people
#'   the model has not seen.
#'
#' @details
#' **The Laplace estimator** optimises the item-side parameters (item
#' parameters, covariate effects, prior means and latent correlations). Each
#' evaluation solves every person's posterior mode, so the gradient is that of
#' the approximate marginal likelihood itself. The approximation uses the
#' observed curvature of each person's posterior at the mode. Laplace is biased
#' for items with free asymptotes and in several dimensions, so by default 3PL
#' and 4PL fits, and fits in more than one dimension, are finished on a more
#' accurate approximation (`refine` in [irtControl()]).
#'
#' **The joint posterior mode** (`marginalApprox = "map"`) maximises over item
#' parameters and abilities together. Its latent scale is set by the priors:
#' multiplying every loading by a number and dividing every ability by it
#' leaves the likelihood unchanged, so the scale of the joint mode is set by
#' the ability prior and the loading prior. Loadings come out larger
#' than the truth, more so with more persons per item. Compare such a fit with
#' others only after linking the item parameters. It cannot estimate a latent
#' correlation. Its [logLik()][logLik.bigIRT_fit] is the marginal likelihood at the MAP
#' estimates, so information criteria compare the two estimators.
#'
#' **Covariates** are matched to response rows, so they may vary within a
#' person or an item. The likelihood uses each row's value; person and item
#' summaries report their means.
#'
#' **Row order.** The data are sorted by person before fitting. `fit$pars$p`,
#' the probability of the observed response, and `fit$pars$pcorrect`, the
#' probability of a correct one, are returned in the row order of `dat`, so the
#' row numbers used for `trainingRows` index them. Other row-level results
#' (`b_row`, `eta_row`, `row_ability`, `fit$prepared`) are in the internal
#' order; `fit$pars$originalRow` maps between the two.
#'
#' @return A `bigIRT_fit` object, a list whose main parts are:
#' \describe{
#'   \item{`itemPars`}{One row per item: `A`, `B` (an intercept), `C`, `D`,
#'     and with several dimensions one loading column per dimension,
#'     `A_<scale>`.}
#'   \item{`personPars`}{One row per person: `Ability` and its posterior SD
#'     `AbilitySD` (with several dimensions `Ability_<scale>` and
#'     `AbilitySD_<scale>`), then the person's mean of each covariate.}
#'   \item{`pars`}{All estimates, including covariate coefficients
#'     (`Abilitybeta`, `Abeta`, `Bbeta`, ...) and row-level values.}
#'   \item{`covariateEffects`}{Covariate effects on ability, as estimated
#'     (`Ability`) and standardised by the covariate's SD and the latent SD
#'     (`AbilityStd`).}
#'   \item{`personPosterior`}{Each person's posterior mode and precision, and
#'     with `irtControl(keepCovariance = TRUE)` the covariance, given the item
#'     parameters.}
#'   \item{`abilityPrior`}{The ability prior: SDs, correlation (`corr`, and
#'     `estimated_corr`, whether it was estimated) and precision.}
#'   \item{`laplaceStatus`}{Convergence: `converged`, `reason`, the convergence
#'     certificate and any problems found. Used by both estimators.}
#'   \item{`laplaceDiagnostics`}{With `irtControl(diagnostics = TRUE)`, one row
#'     per objective evaluation, for `plot(fit, "convergence")`.}
#'   \item{`optim`}{The optimiser's result. `optim$logLik` is the objective,
#'     which includes the priors; use [logLik()][logLik.bigIRT_fit] for the likelihood.}
#'   \item{`prepared`}{The data in the form the estimation code uses (indices,
#'     response vectors, fixed values, prior settings), not the input data.}
#' }
#'
#' @section Functions for fitted models:
#' \describe{
#'   \item{Printing and plots}{`print()`, [summary()][summary.bigIRT_fit], and
#'     [plot()][plot.bigIRT_fit] with `type` `"icc"`, `"information"`,
#'     `"wright"` or `"convergence"`.}
#'   \item{Diagnostics}{[checkConvergence()], [itemFit()], [empiricalICC()],
#'     [reliability()].}
#'   \item{Standard errors and information}{[itemInformation()],
#'     [testInformation()], [vcov()][vcov.bigIRT_fit], [tidyIRT()].}
#'   \item{Model comparison and validation}{[logLik()][logLik.bigIRT_fit], `AIC()`,
#'     `BIC()`, [informationCriteria()], [looIRT()], [heldoutResponseMetrics()],
#'     [heldoutPersonLogLik()], [heldoutGain()].}
#'   \item{Model tests}{[scoreTest()], [modificationTests()],
#'     [improveModel()].}
#'   \item{Person scores and scale}{`fit$personPars`, [wleIRT()],
#'     [normaliseIRT()].}
#'   \item{Reporting and export}{[reportIRT()], [tidyIRT()], [as.mirt()].}
#' }
#' @aliases bigIRT_fit
#' @export
#'
#' @examples
#' sim <- simIRT(Nsubs = 300, Nitems = 20, ASD = .2, BSD = 1,
#'   logitCMean = -20, logitCSD = 0)
#' fit <- fitIRT(sim$dat, pl = 2, cores = 1)
#' fit
#' head(fit$itemPars)
#' head(fit$personPars)
#'
#' ## The joint posterior mode: same arguments, same output.
#' fit_map <- fitIRT(sim$dat, pl = 2, cores = 1, marginalApprox = "map")
#' logLik(fit_map)
#'
#' \donttest{
#' ## Two scales of 20 items each (items 1-20 and 21-40). Each item loads on
#' ## its own scale, and item 1 also on the second.
#' sim2 <- simIRT(Nsubs = 300, Nitems = 20, Nscales = 2, ASD = .2,
#'   logitCMean = -20, logitCSD = 0)
#' L <- matrix(0, 40, 2, dimnames = list(1:40, 1:2))
#' L[1:20, 1] <- NA
#' L[21:40, 2] <- NA
#' L[1, 2] <- NA
#' fit2 <- fitIRT(sim2$dat, pl = 2, cores = 1, loadings = L)
#' head(fit2$itemPars)
#' }
fitIRT <- function(dat, score = 'score', id = 'id', item = 'Item', scale = 'Scale', pl = 1,
  marginalApprox = c("laplace", "map"),
  personDat = NULL, personPreds = character(),
  itemDat = NULL,
  loadings = NULL, loadingsFixed = NULL, signedLoadings = NULL,
  AitemPreds = character(),
  BitemPreds = character(),
  CitemPreds = character(),
  DitemPreds = character(),
  itemSpecificBetas = FALSE,
  priors = TRUE,
  AbilityCorr = NULL,
  estMeans = c('A', 'B', 'C', 'D'),
  estimateAbilityCorr = "auto",
  ebayes = FALSE,
  control = irtControl(),
  normalise = FALSE,
  dropPerfectScores = FALSE, trainingRows = NULL,
  cores = NULL, verbose = 0L, keepInternals = FALSE, startFrom = NULL, abilityBetaMap = NULL, ...){

  bigIRT_check_dots(list(...))
  bigIRT_check_options()
  cores <- bigIRT_cores(cores)
  ## "Absent" is NULL in the signature; the body below tests these with
  ## is.na().
  if(is.null(personDat)) personDat <- NA
  if(is.null(itemDat)) itemDat <- NA
  if(is.null(loadings)) loadings <- NA
  if(is.null(loadingsFixed)) loadingsFixed <- NA
  if(is.null(trainingRows)) trainingRows <- seq_len(nrow(dat))
  ## The grouped arguments (R/control.R), unpacked into the names the rest of
  ## this function uses.
  ctl <- bigIRT_complete(control, irtControl, "control")
  laplaceOptimizer <- ctl$optimizer; laplaceOuterIter <- ctl$maxIter
  laplaceTol <- ctl$tol; laplaceGradTol <- ctl$gradTol; laplaceTolScale <- ctl$tolScale
  laplacePolish <- ctl$polish; laplacePersonTol <- ctl$personTol
  laplaceCertify <- ctl$certify; laplaceJitter <- ctl$jitter
  laplaceCorrParam <- ctl$corrParam; laplaceRefine <- ctl$refine
  agqNodes <- ctl$agqNodes; agqPoints <- ctl$agqPoints
  laplaceKeepCovariance <- ctl$keepCovariance; laplaceDiagnostics <- ctl$diagnostics
  laplacePlot <- ctl$plot; laplacePlotEvery <- ctl$plotEvery
  ebayesMethod <- ctl$ebayesMethod; ebayesIter <- ctl$ebayesIter
  ebayesCoarse <- ctl$ebayesCoarse; ebayesMinSD <- ctl$ebayesMinSD
  ebayesmultiplier <- ctl$ebayesMultiplier
  ## How the Fisher optimiser's metric is built; carried in the evaluation
  ## context, where the solvers read it.
  metricSettings <- list(type = ctl$metric, dense_max = ctl$metricDenseMax,
    max_nnz = ctl$metricMaxNnz, corr = ctl$corrMetric)
  if(!(isTRUE(priors) || isFALSE(priors) || is.list(priors)))
    stop("`priors` must be TRUE, FALSE or irtPriors().", call. = FALSE)
  pri <- bigIRT_complete(if(is.list(priors)) priors else NULL, irtPriors, "priors")
  priors <- !isFALSE(priors)
  ## No scale column: one dimension (bigIRT_fit_prepare adds it).
  Kdat <- if(scale %in% names(dat)) length(unique(dat[[scale]])) else 1L
  ## (Read before anything assigns to it: a correlation supplied is one to hold.)
  abilityCorrGiven <- !is.null(AbilityCorr)
  if(is.null(AbilityCorr)) AbilityCorr <- diag(1, Kdat)
  normaliseScale <- 1; normaliseMean <- 0
  if(is.list(normalise)){
    bad <- setdiff(names(normalise), c("scale", "mean"))
    if(length(bad)) stop("normalise takes list(scale = , mean = ); not ", paste(bad, collapse = ", "), call. = FALSE)
    normaliseScale <- normalise$scale %||% 1; normaliseMean <- normalise$mean %||% 0
    normalise <- TRUE
  }
  if(!is.null(startFrom) && !inherits(startFrom, "bigIRT_fit") && is.null(startFrom$prepared))
    stop("startFrom must be a fit from fitIRT().", call. = FALSE)
  trainingRows <- bigIRT_validate_fit_inputs(
    dat, score, id, item, if(scale %in% names(dat)) scale else character(), pl,
    controls = list(cores = cores, laplaceOuterIter = laplaceOuterIter,
      laplaceTol = laplaceTol, laplaceGradTol = laplaceGradTol,
      laplacePersonTol = laplacePersonTol,
      laplacePlotEvery = laplacePlotEvery,
      laplaceJitter = laplaceJitter),
    trainingRows = trainingRows,
    predictors = unique(c(personPreds, AitemPreds, BitemPreds, CitemPreds, DitemPreds)))

  ## Persons whose data curvature is clipped to positive semidefinite are
  ## counted (laplaceStatus$clipped_partial, clipped_full) at the fitted
  ## point only; the optimiser resets the count before its final evaluation.
  ## The gradient takes the clip's own derivative (bigirt_clip_inverses), so
  ## the count is a diagnostic, not a warning. bigIRT_laplace_clip_counts()
  ## keeps running totals.
  bigIRT_laplace_clip_counts(reset = TRUE)
  marginalApprox <- match.arg(marginalApprox)
  estimator <- marginalApprox
  signedAsked <- !is.null(signedLoadings) && !isFALSE(signedLoadings) &&
    (is.character(signedLoadings) || isTRUE(any(as.logical(signedLoadings))))
  if(signedAsked && pl < 2)
    stop("signedLoadings needs pl >= 2: a 1PL has no free loadings.", call. = FALSE)
  if(!(isTRUE(estimateAbilityCorr) || isFALSE(estimateAbilityCorr) || identical(estimateAbilityCorr, "auto")))
    stop("estimateAbilityCorr must be TRUE, FALSE or \"auto\".", call. = FALSE)
  if(is.numeric(laplaceCertify))
    stop("irtControl(certify) is TRUE, FALSE, \"fast\" or \"exact\"; the exact route's ",
      "time budget, formerly a number given as certify, is irtControl(certifyBudget = ).",
      call. = FALSE)
  if(!(isTRUE(laplaceCertify) || isFALSE(laplaceCertify) ||
       identical(laplaceCertify, "fast") || identical(laplaceCertify, "exact")))
    stop("irtControl(certify) must be TRUE, FALSE, \"fast\" or \"exact\".", call. = FALSE)

  ## Data preparation (R/prepare.R): indices, response vectors, fixed-value
  ## maps and prior hyperparameters in the person-sorted internal order, and
  ## the two closures that map results back to the caller's rows and labels.
  prep <- bigIRT_fit_prepare(dat, score = score, id = id, item = item, scale = scale, pl = pl,
    personDat = personDat, personPreds = personPreds, itemDat = itemDat, loadings = loadings,
    loadingsFixed = loadingsFixed, signedLoadings = signedLoadings, AitemPreds = AitemPreds,
    BitemPreds = BitemPreds, CitemPreds = CitemPreds, DitemPreds = DitemPreds,
    itemSpecificBetas = itemSpecificBetas, priors = priors, pri = pri, AbilityCorr = AbilityCorr,
    estMeans = estMeans, abilityBetaMap = abilityBetaMap, dropPerfectScores = dropPerfectScores,
    trainingRows = trainingRows, normalise = normalise)
  sdat <- prep$sdat; itemSetup <- prep$itemSetup
  itemIndex <- prep$itemIndex; scaleIndex <- prep$scaleIndex; idIndex <- prep$idIndex
  fixedAbilityLogical <- prep$fixedAbilityLogical; loadingValues <- prep$loadingValues
  Nitems <- prep$Nitems; Nsubs <- prep$Nsubs; Nscales <- prep$Nscales
  item_pred_names <- prep$item_pred_names; person_pred_names <- prep$person_pred_names
  restore_input_row_order <- prep$restore_input_row_order
  apply_fit_dimnames <- prep$apply_fit_dimnames
  rm(prep, dat, personPreds)
  ## The run-off screen's settings travel with the prepared data, so that the
  ## certificate, the refinement and anything screening the fit afterwards
  ## all use the fit's own (bigIRT_runaway_slope).
  sdat$runawaySlope <- as.numeric(ctl$runawaySlope)
  sdat$runawayProbeItems <- as.integer(ctl$runawayProbeItems)

  ## ---- Estimation -------------------------------------------------------
  ## Both estimators optimise the item-side parameters -- item parameters,
  ## their covariate coefficients and means, the person-covariate
  ## coefficients and the ability mean -- with every person's mode solved
  ## inside each evaluation (bigIRT_laplace_optimize_direct). They differ only
  ## in the objective: the Laplace marginal, or the joint posterior profiled
  ## over the persons (R/mapBackend.R). Everything else -- the optimiser, the
  ## empirical-Bayes rounds, the certificate, the output -- is shared.
  ##
  ## With every ability fixed there is nothing to integrate over: the two
  ## objectives are then the same function up to a constant, and the joint one
  ## is the cheaper to evaluate.
  if(identical(estimator, "laplace") && !any(sdat$fixedAbilityLogical == 0L)){
    warning("marginalApprox = \"laplace\" found no free ability parameters, so there is ",
      "nothing to integrate over; fitting the joint mode (marginalApprox = \"map\") instead.",
      call. = FALSE)
    estimator <- "map"
  }
  isMAP <- identical(estimator, "map")
  verbose <- as.integer(verbose)
  collectDirectDiag <- isTRUE(laplaceDiagnostics) || isTRUE(laplacePlot)
  bigIRT_local_threads(cores)
  laplace_trace <- function(level, ...){
    if(verbose >= level) message(...)
  }
  direct_plot_callback <- if(isTRUE(laplacePlot)) {
    function(history){
      diagdf <- data.table::rbindlist(history, fill = TRUE)
      bigIRT_plot_laplace_diag_df(diagdf)
      bigIRT_refresh_plot_device()
    }
  } else NULL
  wall_time_sec <- function() as.numeric(proc.time()[["elapsed"]])
  ## "auto": estimated wherever it is identified and the estimator can
  ## estimate it -- several dimensions, each item loading on one of them
  ## (free, or fixed away from zero), the Laplace estimator, and no
  ## correlation supplied to hold.
  if(identical(estimateAbilityCorr, "auto")){
    perItem <- rowSums(is.na(loadingValues) | loadingValues != 0)
    estimateAbilityCorr <- sdat$Nscales > 1L && !isMAP && !abilityCorrGiven && all(perItem <= 1L)
  }
  if(isTRUE(estimateAbilityCorr) && sdat$Nscales <= 1L){
    warning("estimateAbilityCorr ignored for unidimensional fits.", call. = FALSE)
    estimateAbilityCorr <- FALSE
  }
  estimateAbilityCorr <- isTRUE(estimateAbilityCorr)
  ## The joint mode cannot estimate it; the note at the end of R/mapBackend.R
  ## says why.
  if(estimateAbilityCorr && isMAP)
    stop("estimateAbilityCorr = TRUE needs marginalApprox = \"laplace\". Joint MAP sets the ",
      "latent scale from the priors rather than the data -- its loadings come out inflated and ",
      "its abilities shrunk -- and no correlation estimated alongside it is consistent: as a ",
      "parameter of the joint objective it runs to the boundary, and by EM it is biased ",
      "towards zero. Fix AbilityCorr instead, or fit with the Laplace estimator.", call. = FALSE)
  ## Estimating the latent correlation needs the person posterior covariances:
  ## the gradient's M-step-like term is an average second moment, and the modes
  ## alone are shrunk and would understate (or, under a correlated prior,
  ## overstate) it.
  if(estimateAbilityCorr) laplaceKeepCovariance <- TRUE

  state <- bigIRT_laplace_initial_state(sdat, eps = laplaceJitter, corr_paramization = laplaceCorrParam)
  if(!is.null(startFrom)){
    state <- bigIRT_laplace_warm_state(state, sdat, startFrom, labels = list(
      items = bigIRT_index_labels(itemIndex), scales = bigIRT_index_labels(scaleIndex),
      ids = bigIRT_index_labels(idIndex),
      personPreds = if(sdat$NpersonPreds > 0L) person_pred_names else character(),
      Bpreds = BitemPreds, estimate_corr = estimateAbilityCorr))
    laplace_trace(1, "Laplace: starting from the estimates of a previous fit (startFrom).")
  }
  priorPrecision <- bigIRT_laplace_prior_mats(sdat, jitter = laplaceJitter)$precision_array
  laplace_trace(1, sprintf(
    "%s: starting prior-anchored fit with %d persons, %d items, %d dimensions, max_iter=%d.",
    if(isMAP) "Joint MAP" else "Laplace", sdat$Nsubs, sdat$Nitems, sdat$Nscales, laplaceOuterIter
  ))
  t_direct <- wall_time_sec()
  ## Quadrature refinement of the final pass; see irtControl(refine).
  free_asymptotes <- (sdat$Nitems - sdat$NfixedC) > 0 || (sdat$Nitems - sdat$NfixedD) > 0
  ## "auto": with free asymptotes, quadrature at every dimension (the
  ## anchored-ANOVA rule beyond three); without, nothing at one dimension,
  ## quadrature at two and three, second-order Laplace beyond. Not
  ## quasi-Monte Carlo: at 256 points in nine dimensions a refinement held on
  ## fixed points runs away (693 evaluations, correlations 100 SE off) -- the
  ## optimiser finds parameters a few points favour -- and 1,024 points sit
  ## up to 1.6 SE from 4,096. The second-order correction is deterministic
  ## and cannot be exploited that way.
  ## Measured against 9^K product-rule optima (dev/optim/mdim_lowk.R,
  ## mdim_refine.R), in standard errors of the loadings:
  ##   2PL  K = 1: Laplace 0.03 off -- nothing to refine.
  ##   2PL  K = 2..9: Laplace -0.12 to -0.22 on average; second-order
  ##        Laplace within 0.02, stable (the curvature is always positive),
  ##        at about Laplace's own cost.
  ##   3PL  K = 1: Laplace +0.5; K = 2 and 3: -1.1 to -1.4 on average, up
  ##        to 4. The product rule with 7 (K = 2) or 5 (K = 3) nodes a
  ##        dimension is within 0.1; second-order Laplace diverges on one of
  ##        two such fits, its correction unbounded where the 3PL curvature
  ##        is not positive.
  ##   3PL  K = 5 and 9: Laplace -1.1 to -1.6 on average, up to 7 (loadings
  ##        16% low at K = 9). Second-order Laplace and fixed QMC points
  ##        are exploited (49 and 145 SE off); the anchored-ANOVA expansion
  ##        in low-dimensional quadrature rules (bigIRT_anova_rule,
  ##        dev/optim/pairs_fit.R) is not: at K = 9 within 0.5 SE, at 10
  ##        times Laplace's time and a twelfth of the reference's.
  ##   4PL  K = 5: Laplace up to 13 SE off; the same rule within 2.
  ## The 2PL figures above have every person answer many items. With two or
  ## three responses per person and dimension (the paper's Study 2, K = 3,
  ## priors on) second-order Laplace sits off the quadrature optimum in every
  ## fit -- primary loadings RMSE .283 against .235, all of 20 replications
  ## -- and at 1,350 persons 2 to 4 per cent of fits certify a spurious
  ## optimum with one item at a discrimination of 4 to 10, where quadrature
  ## puts it at 1.6 and an EM fit at under 2; plain Laplace does the same. So
  ## up to K = 3, where product rules are cheap (four to five times the cost
  ## of second-order Laplace there), the 2PL is finished by quadrature as
  ## well. Beyond three the anchored-ANOVA rule costs about four times
  ## second-order Laplace at K = 9, which is the default there.
  ##
  ## The same choice gives the marginal likelihood reported for a joint-MAP
  ## fit (below), which has no marginal of its own to refine.
  auto_kind <- if(free_asymptotes) "agq" else if(sdat$Nscales == 1L) "none" else
    if(sdat$Nscales <= 3L) "agq" else "laplace2"
  marginal_kind <- switch(laplaceRefine, none = "none", agq = "agq", laplace2 = "laplace2",
    auto = auto_kind)
  marginal_rule <- switch(marginal_kind, none = NULL,
    agq = bigIRT_agq_rules(sdat$Nscales, nodes = agqNodes, points = agqPoints,
      inflate = ctl$agqInflate, nodes3 = ctl$agqNodes3),
    laplace2 = structure(list(desc = "laplace2", floor = ctl$laplace2Floor),
      class = "bigIRT_laplace2"))
  agq_rule <- if(isMAP) NULL else marginal_rule
  ## The ability-mean, ability-beta and correlation gradients of the Laplace
  ## objective all carry an adjoint term built from H_i^-1, so each of them
  ## needs the posterior covariances retained whether or not the caller asked
  ## for them; the joint objective's gradients need none. The empirical-Bayes
  ## update reads them under either.
  keepCovariance <- isTRUE(laplaceKeepCovariance) ||
    (!isMAP && (sdat$NpersonPreds > 0L || sdat$fixedAbilityMean == 0L)) ||
    (isTRUE(ebayes) && identical(ebayesMethod, "laplace"))
  certifySpec <- if(isFALSE(laplaceCertify) || is.null(laplaceCertify)) NULL else
    list(route = if(isTRUE(laplaceCertify) || identical(laplaceCertify, "fast")) "fast" else "exact",
      budget = max(0, as.numeric(ctl$certifyBudget %||% Inf)[1], na.rm = TRUE),
      tolerance = 10 * laplaceTol,
      floor = ctl$saturationFloor, dense_max = ctl$certifyDenseMax,
      escalate = ctl$certifyEscalate,
      ## So that a verdict naming items names them as the data did.
      item_labels = bigIRT_index_labels(itemIndex),
      scale_labels = bigIRT_index_labels(scaleIndex))

  ## One pass: a fit at the current hyperparameters, from `state`. `final` is
  ## the pass whose estimates are returned. Intermediate empirical-Bayes rounds
  ## only need a fit good enough to estimate the hyperparameters from, so they
  ## run at a coarse tolerance and unpolished; fitting is 96 per cent of an
  ## ebayes run -- the hyperparameter step itself is under 1 -- so this is where
  ## the time is. The certificate belongs to the final pass. Every
  ## empirical-Bayes round is refined too, at its coarse tolerance: the
  ## hyperparameter update reads the item estimates, and Laplace-biased ones
  ## bias it (on one 2,000-item 3PL dataset, Laplace-only rounds take the
  ## guessing SD to 1.83, refined rounds to 0.46). irtControl(ebayesRefine
  ## = FALSE) refines the final pass only.
  fit_pass <- function(state, sdat, final){
    pp <- bigIRT_laplace_prior_mats(sdat, jitter = laplaceJitter)$precision_array
    fit <- bigIRT_laplace_optimize_direct(
      state = state, sdat = sdat, prior_precision = pp,
      niter = max(2L, as.integer(laplaceOuterIter)),
      polish_steps = if(final) as.integer(laplacePolish) else 0L,
      tol = if(final) laplaceTol else laplaceTol * ebayesCoarse,
      jitter = laplaceJitter, person_tol = laplacePersonTol,
      keep_covariance = keepCovariance, cores = cores,
      estimateAbilityCorr = estimateAbilityCorr, corr_paramization = laplaceCorrParam,
      collect_history = collectDirectDiag, plot_callback = direct_plot_callback,
      plot_every = laplacePlotEvery, verbose = verbose,
      trace_fn = function(msg) laplace_trace(2, msg),
      optimizer = laplaceOptimizer,
      refine = if(!final && !isTRUE(ctl$ebayesRefine)) NULL else agq_rule,
      metric = metricSettings, corr_max = ctl$corrMax,
      certify = if(final) certifySpec, objective = estimator)
    list(fit = fit, prior_precision = pp)
  }

  ## Empirical Bayes: refit, update the prior hyperparameters from the fit,
  ## repeat until they stop moving (bigIRT_fit_ebayes); without it, one pass.
  eb <- bigIRT_fit_ebayes(state, sdat, fit_pass,
    rounds = if(isTRUE(ebayes)) max(1L, as.integer(ebayesIter)) else 0L,
    method = ebayesMethod, multiplier = ebayesmultiplier, min_sd = ebayesMinSD,
    trace = laplace_trace)
  directFit <- eb$fit; priorPrecision <- eb$prior_precision; sdat <- eb$sdat
  eb_trace <- eb$trace
  directSec <- wall_time_sec() - t_direct
  state <- directFit$state
  sdat$AbilityCorr <- if(!is.null(state$AbilityCorr)) state$AbilityCorr else sdat$AbilityCorr
  ## The pass's prior precision is built from the correlation it started
  ## from. With the correlation estimated, the stored one must be the
  ## estimate's: fit$internals$priorPrecision is what the score tests and
  ## heldoutPersonLogLik read first, and with the starting (identity)
  ## correlation they would use person posteriors under the wrong prior.
  if(estimateAbilityCorr) priorPrecision <- bigIRT_laplace_prior_mats(sdat, jitter = laplaceJitter)$precision_array
  finalPosterior <- directFit$eval$posterior
  state$AbilityBase <- finalPosterior$theta_mode

  ## A joint-MAP fit has no marginal likelihood of its own, but the model it
  ## estimates does: the same one the Laplace estimator fits. Its value at the
  ## MAP estimates, by the approximation irtControl(refine) would use, is what
  ## logLik() and the information criteria report, so that fits by either
  ## estimator are compared on one scale. The MAP estimates are not the ones
  ## that maximise it, which is the honest comparison to make.
  mapMarginal <- if(isMAP) tryCatch(bigIRT_map_marginal(state = state, sdat = sdat,
    prior_precision = priorPrecision, theta_init = finalPosterior$theta_mode,
    rule = marginal_rule, cores = cores, jitter = laplaceJitter,
    person_tol = laplacePersonTol, corr_paramization = laplaceCorrParam),
    error = function(e){
      warning("The marginal likelihood at the MAP estimates could not be evaluated (",
        conditionMessage(e), "); logLik() and the information criteria are unavailable ",
        "for this fit.", call. = FALSE)
      list(value = NA_real_, item_prior = NA_real_, approx = NA_character_)
    }) else NULL

  fit <- list(pars = list(), optim = list(), prepared = sdat)
  fit$pars <- bigIRT_laplace_constrained_pars(state, sdat, posterior = finalPosterior,
    row_context = directFit$row_context)
  fit$optim <- list(
    method = estimator,
    logLik = directFit$eval$value,
    par = directFit$optim$par,
    target_evals = directFit$optim$target_evals,
    masked_grad_norm = directFit$optim$masked_grad_norm,
    grad = directFit$optim$grad,
    layout = directFit$optim$layout,
    iter = directFit$optim$iter,
    terminate = directFit$optim$terminate
  )
  fit$prepared <- sdat
  fit <- apply_fit_dimnames(fit)
  if(isTRUE(keepInternals)){
    ## What the information and certificate code need to rebuild the
    ## objective at the fitted point (bigIRT_direct_eval_from_fit).
    fit$internals <- list(sdat = sdat, state = state,
      priorPrecision = priorPrecision, thetaBase = state$AbilityBase)
  }
  fit$personPosterior <- list(
    mode = finalPosterior$theta_mode,
    precision = finalPosterior$precision,
    precision_chol = finalPosterior$precision_chol,
    logdet_precision = finalPosterior$logdet_precision,
    covariance = if("covariance" %in% names(finalPosterior)) finalPosterior$covariance else NULL,
    niter = finalPosterior$niter,
    converged = finalPosterior$converged
  )
  fit$laplaceStatus <- bigIRT_fit_status(directFit, sdat, estimator = estimator,
    optimizer = laplaceOptimizer, tolScale = laplaceTolScale, gradTol = laplaceGradTol,
    maxIter = laplaceOuterIter, warm = !is.null(startFrom),
    estimateAbilityCorr = estimateAbilityCorr, mapMarginal = mapMarginal,
    seconds = directSec, eb_trace = eb_trace,
    item_labels = bigIRT_index_labels(itemIndex), scale_labels = bigIRT_index_labels(scaleIndex))
  direct_terminate <- fit$laplaceStatus$optimizer_terminate
  ## Everything the verdict depends on is known here, so it is decided here,
  ## once, and only then reported.
  fit$laplaceStatus <- bigIRT_fit_status_finalise(fit$laplaceStatus,
    posterior_converged = fit$personPosterior$converged,
    logLik = fit$optim$logLik, covariance_retained = !is.null(fit$personPosterior$covariance))
  bigIRT_fit_status_warnings(fit$laplaceStatus, sdat, estimator)
  fit$abilityPrior <- list(
    sd = as.numeric(sdat$AbilitySD),
    corr = as.matrix(if(!is.null(state$AbilityCorr)) state$AbilityCorr else sdat$AbilityCorr),
    precision = as.matrix(directFit$eval$prior_mats$precision),
    estimated_corr = estimateAbilityCorr
  )
  ## A latent correlation the optimiser held at its bound (+-.999 as a partial
  ## correlation; bigIRT_laplace_corr_bounds): the data do not tell those
  ## dimensions apart.
  if(isTRUE(estimateAbilityCorr) && length(state$AbilityCorrPars)){
    cb <- bigIRT_laplace_corr_bounds(list(corr = seq_along(state$AbilityCorrPars)), laplaceCorrParam,
      rmax = ctl$corrMax)
    if(any(abs(state$AbilityCorrPars) >= cb$natural * (1 - 1e-6)))
      warning("A latent correlation is at the bound the estimator holds it within (", ctl$corrMax,
        " as a partial correlation): the data do not tell those dimensions apart. Correlations:\n",
        paste(utils::capture.output(print(round(fit$abilityPrior$corr, 3))), collapse = "\n"), call. = FALSE)
  }
  if(isTRUE(collectDirectDiag))
    fit <- bigIRT_fit_diagnostics(fit, directFit, finalPosterior, seconds = directSec,
      direct_terminate = direct_terminate, plot = laplacePlot)
  if(verbose >= 2L){
    final_t <- directFit$optim$timings
    laplace_trace(2, sprintf(
      paste0(
        "Optimizer summary: iter=%s | terminate=%s | target_evals=%d | ",
        "person=%.2fs | row=%.2fs | item=%.2fs | post=%.2fs | setup=%.2fs | prior=%.2fs | item_grad=%.2fs | ",
        "mean_grad=%.2fs | corr_grad=%.2fs | total_eval=%.2fs"
      ),
      if(!is.null(directFit$optim$iter)) as.character(directFit$optim$iter) else "NA",
      direct_terminate,
      directFit$optim$target_evals,
      final_t$personKernelSec %||% NA_real_,
      final_t$rowAssemblySec %||% NA_real_,
      final_t$itemKernelSec %||% final_t$kernelSec %||% NA_real_,
      final_t$postKernelSec %||% NA_real_,
      final_t$setupSec %||% NA_real_,
      final_t$priorSec %||% NA_real_,
      final_t$itemGradSec %||% NA_real_,
      final_t$abilityMeanSec %||% 0,
      final_t$corrGradSec %||% 0,
      final_t$totalSec %||% NA_real_
    ))
  }
  laplace_trace(1, sprintf(
    "%s: obj=%.6f | approx_grad=%.3g | target_evals=%d | person_conv=%s | t(total)=%.2fs",
    if(isMAP) "Joint MAP" else "Laplace",
    directFit$eval$value,
    directFit$optim$masked_grad_norm,
    directFit$optim$target_evals,
    if(all(finalPosterior$converged)) "yes" else "no",
    directSec
  ))

  if(normalise){
    if(isMAP) bigIRT_map_normalise_warning()
    fit <- bigIRT_fit_normalise(fit, normaliseScale, normaliseMean)
  }
  fit <- bigIRT_fit_tables(fit, itemSetup, item = item, id = id, pl = pl,
    item_pred_names = item_pred_names, person_pred_names = person_pred_names,
    preds = list(A = AitemPreds, B = BitemPreds, C = CitemPreds, D = DitemPreds))

  ## The call, with any large argument value -- the data, or a previous fit
  ## passed as startFrom -- replaced by a placeholder. Called through
  ## do.call(), as improveModel() calls it, match.call() holds the values
  ## themselves: a Mindsteps fit would carry its 20-million-row data and the
  ## whole previous fit, 33 GB where the fit is 9.
  fit$call <- bigIRT_lean_call(match.call())
  fit$backend <- estimator
  class(fit) <- c("bigIRT_fit", "list")

  return(fit)
}
