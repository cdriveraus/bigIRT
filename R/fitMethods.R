## What a fit says about itself: print and summary methods, and the plot of
## the optimiser's history.

bigIRT_plot_laplace_diag_df <- function(diagdf, logGrad = TRUE, showTiming = TRUE){
  if(is.null(diagdf) || nrow(diagdf) == 0) return(invisible(NULL))

  x <- seq_len(nrow(diagdf))
  cols <- grDevices::colorRampPalette(c("#173f5f", "#20639b", "#3caea3", "#f6d55c", "#ed553b"))(max(2, nrow(diagdf)))
  grady <- if(logGrad) log1p(pmax(diagdf$itemGradNorm, 0)) else diagdf$itemGradNorm
  finite_range <- function(x, fallback = c(0, 1)){
    x <- x[is.finite(x)]
    if(!length(x)) return(fallback)
    rng <- range(x)
    if(!all(is.finite(rng)) || diff(rng) <= 0) {
      pad <- if(length(x) && is.finite(x[1])) max(1e-8, abs(x[1]) * 0.05) else 1e-8
      return(c(rng[1] - pad, rng[2] + pad))
    }
    rng
  }
  panels <- if(isTRUE(showTiming)) c(2, 3) else c(2, 2)
  oldpar <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(oldpar))
  graphics::par(mfrow = panels, mar = c(4, 4, 2, 1))

  negobj <- -diagdf$objective
  if(any(is.finite(negobj))){
    objy <- log1p(negobj - min(negobj, na.rm = TRUE))
  } else {
    objy <- rep(NA_real_, nrow(diagdf))
  }
  graphics::plot(x, objy, type = "b", pch = 19, col = cols,
    xlab = "Outer iteration", ylab = "log(1 + objective - min(objective))", main = "Objective")
  if(nrow(diagdf) > 1) graphics::lines(stats::lowess(x, objy, f = 0.6), lwd = 2)

  graphics::plot(x, grady, type = "b", pch = 19, col = cols,
    xlab = "Outer iteration",
    ylab = if(logGrad) "log(1 + gradient norm)" else "Gradient norm",
    main = "Gradient")
  if(nrow(diagdf) > 1) graphics::lines(stats::lowess(x, grady, f = 0.6), lwd = 2)

  ylim_step <- finite_range(c(diagdf$itemStepRms, diagdf$personStepRms))
  graphics::plot(x, diagdf$itemStepRms, type = "b", pch = 19, col = "#20639b",
    xlab = "Outer iteration", ylab = "RMS movement", ylim = ylim_step,
    main = "Parameter Movement")
  graphics::lines(x, diagdf$personStepRms, type = "b", pch = 17, col = "#ed553b")
  graphics::legend("topright", legend = c("Item", "Person"),
    col = c("#20639b", "#ed553b"), pch = c(19, 17), bty = "n", cex = 0.85)

  ylim_sd <- finite_range(c(diagdf$meanPosteriorSD, diagdf$maxPosteriorSD))
  graphics::plot(x, diagdf$meanPosteriorSD, type = "b", pch = 19, col = "#3caea3",
    xlab = "Outer iteration", ylab = "Posterior SD", ylim = ylim_sd,
    main = "Posterior Spread")
  graphics::lines(x, diagdf$maxPosteriorSD, type = "b", pch = 17, col = "#f6d55c")
  graphics::legend("topright", legend = c("Mean SD", "Max SD"),
    col = c("#3caea3", "#f6d55c"), pch = c(19, 17), bty = "n", cex = 0.85)

  if(isTRUE(showTiming)){
    ## One evaluation is one step, so there is no separate person or refresh
    ## timing to plot.
    graphics::plot(x, diagdf$outerIterSec, type = "b", pch = 19, col = "#173f5f",
      xlab = "Outer iteration", ylab = "Seconds",
      ylim = c(0, max(diagdf$outerIterSec, na.rm = TRUE)),
      main = "Evaluation Timing")

    relimp <- ifelse(is.finite(diagdf$relativeImprove), diagdf$relativeImprove, NA_real_)
    ymax <- suppressWarnings(max(relimp, na.rm = TRUE))
    if(!is.finite(ymax) || ymax <= 0) ymax <- 1
    relimp_plot <- relimp
    if(all(!is.finite(relimp_plot))) relimp_plot <- rep(0, length(x))
    graphics::plot(x, relimp_plot, type = "b", pch = 19, col = cols,
      xlab = "Outer iteration", ylab = "Relative improvement",
      ylim = c(0, ymax), main = "Relative Improvement")
  }

  invisible(diagdf)
}

bigIRT_refresh_plot_device <- function(){
  try(utils::flush.console(), silent = TRUE)
  try(grDevices::dev.flush(), silent = TRUE)
  invisible(NULL)
}

## What a fit's estimator and objective are called in printed output.
bigIRT_estimator_label <- function(backend, marginal = NULL){
  if(identical(backend, "map")) return("joint MAP")
  switch(marginal %||% "laplace", agq = "Laplace, refined by adaptive quadrature",
    laplace2 = "Laplace, refined by second-order Laplace", "Laplace")
}

#' @export
print.bigIRT_fit <- function(x, ...){
  backend <- x$backend %||% "laplace"
  dat <- x$prepared
  cat(sprintf("bigIRT fit: %s | %s persons, %s items, %s dimensions\n",
    bigIRT_estimator_label(backend, x$laplaceStatus$marginal),
    dat$Nsubs %||% NA_integer_, dat$Nitems %||% NA_integer_, dat$Nscales %||% NA_integer_))
  if(!is.null(x$optim$logLik)) cat(sprintf("Objective: %.6f%s\n", x$optim$logLik,
    if(identical(backend, "map")) " (joint log posterior; logLik() gives the marginal likelihood)" else ""))
  status <- x$laplaceStatus
  if(!is.null(status)){
    cat(sprintf("Optimiser: %s after %s iteration(s) [%s]\n",
      if(isTRUE(status$converged)) "strictly converged" else "not strictly converged",
      status$outer_iters %||% NA_integer_, status$reason %||% "unknown"))
    if(!isTRUE(status$converged))
      cat("See checkConvergence(fit) for the gradient by parameter block, and",
        "plot(fit, \"convergence\") for the optimiser's trace.\n")
    if(isTRUE(status$beta_frozen)) cat("Note: person-predictor effects were held fixed.\n")
  }
  if(!is.null(status$certificate)) cat(bigIRT_certificate_line(status$certificate), "\n", sep = "")
  if(!is.null(status$diverged) && is.null(status$certificate$diverged))
    cat("Run off (see laplaceStatus$diverged): ", bigIRT_name_list(paste0("item ",
      status$diverged$item, " ", status$diverged$parameter)), "\n", sep = "")
  invisible(x)
}

#' Summarise a fit
#'
#' The main results of a fit in one place: convergence, the numbers of persons,
#' items, responses and dimensions, the spread of the item parameters and
#' abilities, typical standard errors, the effective number of parameters,
#' reliability, AIC, and the prediction of held-out responses when
#' `trainingRows` left some out.
#'
#' @param object A fit from [fitIRT()].
#' @param se Include standard errors. They come from the fit's convergence
#'   certificate when it stored them; otherwise from a quick approximation,
#'   which needs `keepInternals = TRUE`.
#' @param ... Not used.
#' @return An object of class `summary.bigIRT_fit`, which prints itself.
#' @examples
#' set.seed(1)
#' sim <- simIRT(Nsubs = 300, Nitems = 15, NitemsAnswered = 15, ASD = .2, BSD = 1,
#'   logitCMean = -20, logitCSD = 0)
#' fit <- fitIRT(sim$dat, pl = 2, cores = 1)
#' summary(fit)
#' @export
summary.bigIRT_fit <- function(object, se = TRUE, ...){
  ability <- as.matrix(object$pars$Ability)
  items <- as.data.frame(object$itemPars)
  ## The exact covariance when the fit's certificate kept it (R/certify.R),
  ## which costs nothing here. Otherwise the fast closed-form weight, not the
  ## differenced one: a summary should not cost hundreds of objective
  ## evaluations. Its standard errors run about six per cent small, which is
  ## said on the printed output.
  exact <- !is.null(object$laplaceStatus$certificate$covariance$items)
  info <- if(isTRUE(se) && (exact || !is.null(object$internals)))
    tryCatch(itemInformation(object, method = if(exact) "exact" else "profile"),
      error = function(e) NULL) else NULL
  rel <- tryCatch(reliability(object), error = function(e) NULL)
  ic <- tryCatch(informationCriteria(object), error = function(e) NULL)
  out <- list(
    call = object$call, backend = object$backend, status = object$laplaceStatus,
    n = c(persons = as.integer(object$prepared$Nsubs), items = as.integer(object$prepared$Nitems),
          responses = as.integer(object$prepared$Nobs), dimensions = as.integer(object$prepared$Nscales)),
    item_summary = if(nrow(items)) summary(items[, intersect(c("A", "B", "C", "D"), names(items)), drop = FALSE]) else NULL,
    ability_summary = if(length(ability)) summary(ability) else NULL,
    se_summary = if(!is.null(info)) apply(info$se, 2, stats::median, na.rm = TRUE) else NULL,
    se_method = if(!is.null(info)) info$method else NULL,
    edf = if(!is.null(info)) info$edf_total else NULL,
    reliability = rel,
    aic = if(!is.null(ic)) ic$value[ic$criterion == "AIC" & ic$df_type == "effective"][1] else NULL,
    heldout = tryCatch(heldoutResponseMetrics(object), error = function(e) NULL)
  )
  class(out) <- "summary.bigIRT_fit"
  out
}

#' @export
print.summary.bigIRT_fit <- function(x, ...){
  cat(sprintf("bigIRT summary (%s)\n", bigIRT_estimator_label(x$backend %||% "laplace", x$status$marginal)))
  if(!is.null(x$n)) cat(sprintf("%s persons, %s items, %s responses, %s dimension(s)\n",
    x$n[["persons"]], x$n[["items"]], x$n[["responses"]], x$n[["dimensions"]]))
  if(!is.null(x$status)) cat(sprintf("Termination: %s%s\n", x$status$reason %||% "unknown",
    if(isTRUE(x$status$converged)) "" else "  [NOT converged -- see checkConvergence()]"))
  if(!is.null(x$aic)) cat(sprintf("AIC (effective df): %.1f\n", x$aic))
  if(!is.null(x$item_summary)){ cat("\nItem parameters:\n"); print(x$item_summary) }
  if(!is.null(x$se_summary))
    cat(sprintf("Median standard error: %s  (%s)\n",
      paste(sprintf("%s %.3f", names(x$se_summary), x$se_summary), collapse = "  "),
      if(identical(x$se_method, "exact")) "the certificate's curvature; see ?itemInformation" else
        "about 6% small; see ?itemInformation"))
  if(!is.null(x$edf)) cat(sprintf("Effective item parameters: %.1f\n", x$edf))
  if(!is.null(x$ability_summary)){ cat("\nAbilities:\n"); print(x$ability_summary) }
  if(!is.null(x$reliability)){ cat("\nReliability:\n"); print(x$reliability, row.names = FALSE) }
  if(!is.null(x$heldout))
    cat(sprintf("\nHeld out (%s responses): log loss %.4f, Brier %.4f (base rate %.4f), AUC %.3f\n",
      x$heldout$heldout_responses, x$heldout$log_loss, x$heldout$brier,
      x$heldout$item_base_brier, x$heldout$auc))
  invisible(x)
}
