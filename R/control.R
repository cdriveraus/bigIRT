## Grouped fitIRT() arguments: how the fit is computed (irtControl) and the
## prior (irtPriors).
##
## Both constructors return only the fields the caller set, and fitIRT() fills
## the rest from the constructor's own defaults. That keeps modifyList() honest:
## improveModel() merges its own settings with the caller's, and a full list of
## defaults on either side would silently override the other.

#' Settings for how a fit is computed
#'
#' Settings that change how [fitIRT()] computes the estimate, or what it keeps,
#' but not the model. Pass the result as `fitIRT(control = irtControl(...))`;
#' settings not given keep their defaults. The ones most often changed are
#' `refine`, `maxIter`, `keepCovariance` and `diagnostics`.
#'
#' @param optimizer `"fisher"` or `"mize"`. `"fisher"` is a limited-memory
#'   quasi-Newton (L-BFGS) method shaped by the Fisher information of the
#'   marginal likelihood, which stops when the predicted gain falls below
#'   `tol`. `"mize"` is L-BFGS from the mize package followed by a few Newton
#'   steps (`polish`); it is also used when the Fisher information would be too
#'   large to build (`metricMaxNnz`).
#' @param maxIter Maximum number of optimiser iterations. A safety limit: fits
#'   normally stop on `tol` first.
#' @param tol Stopping tolerance. For `"fisher"`, the predicted remaining gain
#'   in log-likelihood, in nats; for `"mize"`, the change in objective and the
#'   gradient norm.
#' @param gradTol,tolScale Used only to label a fit as converged when the
#'   convergence certificate gives no verdict (`certify = FALSE`): the fit
#'   counts as converged when the optimiser's predicted gain is below `tol`, or
#'   the item gradient norm, divided by the size of the objective
#'   (`tolScale = "relative"`) or by the number of responses (`"per_obs"`), is
#'   below `gradTol`. Neither changes the estimate.
#' @param polish For `optimizer = "mize"`, the maximum number of Newton steps
#'   after L-BFGS stops; `NA` means 8. Under `"fisher"` it must be `NA` or 0.
#' @param personTol Gradient tolerance for each person's posterior mode. The
#'   tighter it is, the less the objective depends on where each mode search
#'   started.
#' @param certify How to check convergence at the end of the fit. The check
#'   computes the curvature of the objective and certifies the fit when the
#'   predicted remaining gain is below `10 * tol`, no direction has negative
#'   curvature, and no parameter is stuck where its transformation is flat.
#'   Items whose response curve has become a step (`runawaySlope`) make the
#'   verdict `"diverged"`. The verdict sets `fit$laplaceStatus$converged`, and
#'   its curvature gives the default standard errors.
#'   `TRUE` or `"fast"` builds the curvature item by item, leaving out the
#'   coupling between items through shared persons; it costs a few objective
#'   evaluations. `"exact"` differences the whole gradient, two evaluations per
#'   parameter, which suits small fits only (`certifyBudget`). `FALSE` skips
#'   the check.
#' @param jitter Small value added to each person's posterior precision for
#'   numerical stability.
#' @param corrParam How an estimated latent correlation matrix is
#'   parameterised: `"cpc"` (canonical partial correlations) or
#'   `"normalized_chol"` (a Cholesky factor with normalised rows). Both reach
#'   every correlation matrix, so only the optimiser's path depends on it.
#' @param refine How to finish a Laplace fit. The Laplace approximation is
#'   biased when asymptotes are free and in several dimensions, so the fit is
#'   continued from the Laplace optimum on a more accurate approximation of each
#'   person's integral:
#'   \itemize{
#'   \item `"auto"`: adaptive quadrature for 3PL and 4PL models, and for 1PL
#'   and 2PL models in two or three dimensions; second-order Laplace for 1PL
#'   and 2PL models in four or more; nothing for 1PL and 2PL models in one
#'   dimension.
#'   \item `"agq"`: adaptive Gauss-Hermite quadrature, a product rule up to
#'   three dimensions and an expansion in rules on pairs (and triples) of
#'   dimensions beyond.
#'   \item `"laplace2"`: the Laplace approximation plus its next correction
#'   term. It costs the same in any dimension, but is less accurate than
#'   quadrature when persons have few responses per dimension.
#'   \item `"none"`: Laplace only.
#'   }
#'   Use `"agq"` when fitting without item priors (`priors = FALSE`): Laplace
#'   then favours step-like response curves for weakly identified items. The
#'   reported log-likelihood is the one the fit finished on. Under
#'   `marginalApprox = "map"`, `refine` only sets how [logLik()][logLik.bigIRT_fit]
#'   computes the marginal likelihood.
#' @param agqNodes,agqPoints Size of the quadrature for `refine`. `agqNodes` is
#'   the number of nodes per dimension: by default 9, 7 and 5 in one, two and
#'   three dimensions, and 7 for the pairwise rules beyond. `agqPoints`, if
#'   set, replaces the pairwise rules beyond three dimensions with that many
#'   quasi-Monte Carlo points per person; it needs many thousands to be
#'   reliable.
#' @param keepCovariance Store each person's posterior covariance matrix in
#'   `fit$personPosterior$covariance`. The precision is always stored and
#'   functions that need a covariance invert it, so this is rarely needed, and
#'   it takes memory on large data.
#' @param diagnostics Store one row of optimiser diagnostics per objective
#'   evaluation in `fit$laplaceDiagnostics`, for `plot(fit, "convergence")`.
#' @param plot,plotEvery Draw the optimiser's progress while fitting, every
#'   `plotEvery` iterations.
#' @param ebayesMethod,ebayesIter,ebayesCoarse,ebayesMinSD,ebayesMultiplier,ebayesRefine
#'   Empirical Bayes settings, used with `fitIRT(ebayes = TRUE)`.
#'   `ebayesMethod = "laplace"` maximises an approximate marginal likelihood of
#'   the hyperparameters; `"moment"` is a faster variance-components rule whose
#'   SDs are floored at `ebayesMinSD` and multiplied by `ebayesMultiplier`.
#'   `ebayesIter` is the maximum number of rounds, which stop early once no
#'   hyperparameter moves by more than 0.001. Intermediate rounds stop at the
#'   tolerance `tol * ebayesCoarse`, and are refined like the final fit unless
#'   `ebayesRefine = FALSE`.
#' @param metric,metricDenseMax,metricMaxNnz The matrix that shapes the
#'   `"fisher"` optimiser. `"auto"` uses the dense Fisher information up to
#'   `metricDenseMax` free parameters and its block-diagonal part beyond;
#'   `"dense"` and `"blockdiag"` force one; `"none"` switches to the `"mize"`
#'   optimiser. No matrix with more than `metricMaxNnz` entries is built.
#' @param corrMax,corrMetric While latent correlations are estimated, the
#'   bound on each partial correlation (a correlation ending on it gives a
#'   warning), and how their curvature for the optimiser is formed:
#'   `"analytic"`, or `"fd"` by finite differences.
#' @param agqNodes3,agqInflate,laplace2Floor Finer settings of the
#'   refinements: the nodes per dimension of the three-way correction beyond
#'   three dimensions (0 drops it); the spread of the quasi-Monte Carlo points
#'   (`agqPoints`) relative to the Laplace approximation; and a floor on the
#'   curvature in the second-order Laplace correction (0 for none).
#' @param runawaySlope,runawayProbeItems The screen for items whose response
#'   curve has become a step: a loading steeper than `runawaySlope` logits per
#'   ability SD, or an intercept that many logits beyond every ability within
#'   four SDs. Such items make the convergence verdict `"diverged"` and are
#'   listed in `fit$laplaceStatus$diverged`; up to `runawayProbeItems` of them
#'   are tested by pulling them back. `Inf` turns the screen off.
#' @param saturationFloor,certifyDenseMax,certifyEscalate,certifyBudget Finer
#'   settings of the convergence check: the derivative below which a
#'   transformed parameter counts as stuck; the largest number of parameters
#'   whose curvature is factorised densely; the seconds within which a
#'   `"fast"` verdict of negative curvature is checked again by the `"exact"`
#'   route (0 for never); and the seconds the `"exact"` route may take before
#'   it is skipped.
#' @return A list of class `bigIRT_control` holding the settings given.
#' @seealso [irtPriors()], [fitIRT()]
#' @examples
#' irtControl(refine = "none", keepCovariance = TRUE)
#' @export
irtControl <- function(optimizer = c("fisher", "mize"), maxIter = 500L, tol = 1e-4,
                       gradTol = 1e-4, tolScale = c("relative", "per_obs"), polish = NA,
                       personTol = 1e-6, certify = TRUE, jitter = 1e-6,
                       corrParam = c("cpc", "normalized_chol"),
                       refine = c("auto", "agq", "laplace2", "none"), agqNodes = NULL,
                       agqPoints = NULL, keepCovariance = FALSE, diagnostics = FALSE,
                       plot = FALSE, plotEvery = 1L,
                       ebayesMethod = c("laplace", "moment"), ebayesIter = 5L,
                       ebayesCoarse = 1000, ebayesMinSD = 0.05, ebayesMultiplier = 2,
                       ebayesRefine = TRUE,
                       metric = c("auto", "dense", "blockdiag", "none"),
                       metricDenseMax = 1000L, metricMaxNnz = 5e7,
                       corrMax = .999, corrMetric = c("analytic", "fd"),
                       agqNodes3 = 3L, agqInflate = 1.15, laplace2Floor = 0,
                       runawaySlope = 20, runawayProbeItems = 10L,
                       saturationFloor = 1e-3, certifyDenseMax = 2000L,
                       certifyEscalate = 60, certifyBudget = Inf){
  bigIRT_given_args(match.call(), environment(), "bigIRT_control")
}

#' Prior distributions for a fit
#'
#' Pass the result as `fitIRT(priors = irtPriors(...))`. Values not given keep
#' their defaults; `fitIRT(priors = FALSE)` fits without priors.
#'
#' Each item parameter has a normal prior on the scale it is estimated on. The
#' prior's mean is estimated (see `estMeans` in [fitIRT()]) and has a normal
#' prior of its own. For each parameter, `*mean` is that mean's prior centre and
#' starting value, `*sd` the SD of the item parameters around it, and `*meanSD`
#' the SD of the mean's prior.
#'
#' @param Amean,Asd,AmeanSD Loadings, estimated as `raw` with loading
#'   `log(1 + exp(raw))`. Defaults 0.542 (a loading of 1), 1 and 1.
#' @param Bmean,Bsd,BmeanSD Intercepts. Defaults 0, 2.5 and `Bsd`.
#' @param Cmean,Csd,CmeanSD Lower asymptotes, estimated on the logit of `2c`,
#'   so a lower asymptote is at most 0.5. Defaults 0, 1 and `Csd`.
#' @param Dmean,Dsd,DmeanSD Upper asymptotes, estimated on the logit of
#'   `2d - 1`, so an upper asymptote is at least 0.5. Defaults 0, 1 and `Dsd`.
#' @param abilityMean,abilitySD,abilityMeanSD The ability prior's mean and SD,
#'   and the SD of the mean's prior when it is estimated; one value, or one per
#'   dimension. Defaults 0, 1 and 1.
#' @param betaSD Prior SD of every covariate coefficient, for persons and
#'   items. Default 10.
#' @return A list of class `bigIRT_priors` holding the values given.
#' @seealso [irtControl()], [fitIRT()]
#' @examples
#' irtPriors(Bsd = 1.5, abilitySD = c(1, 1.2))
#' @export
irtPriors <- function(Amean = .542, Asd = 1, AmeanSD = 1,
                      Bmean = 0, Bsd = 2.5, BmeanSD = NULL,
                      Cmean = 0, Csd = 1, CmeanSD = NULL,
                      Dmean = 0, Dsd = 1, DmeanSD = NULL,
                      abilityMean = 0, abilitySD = 1, abilityMeanSD = 1,
                      betaSD = 10){
  bigIRT_given_args(match.call(), environment(), "bigIRT_priors")
}

## The arguments a constructor call actually named, evaluated, as a classed
## list. Character choices are matched against their formals' choices here,
## so a misspelt value fails at the call that wrote it.
bigIRT_given_args <- function(call, env, cls){
  given <- setdiff(as.character(names(as.list(call))[-1]), "")
  fn <- sys.function(sys.parent())
  f <- formals(fn)
  out <- mget(given, envir = env)
  for(a in given){
    choices <- tryCatch(eval(f[[a]]), error = function(e) NULL)
    if(is.character(choices) && length(choices) > 1L && is.character(out[[a]]))
      out[[a]] <- match.arg(out[[a]], choices)
  }
  structure(out, class = c(cls, "list"))
}

## Defaults of a constructor, as the full list fitIRT() works from.
bigIRT_constructor_defaults <- function(fn){
  f <- formals(fn)
  out <- lapply(f, function(x) if(is.null(x)) NULL else eval(x))
  ## Choice vectors default to their first element.
  lapply(out, function(v) if(is.character(v) && length(v) > 1L) v[1L] else v)
}

## A control or priors value as fitIRT() takes it: a constructor result, or a
## plain list with the constructor's argument names, completed from defaults.
bigIRT_complete <- function(x, fn, what){
  if(is.null(x)) x <- list()
  ctor <- if(identical(what, "control")) "irtControl()" else "irtPriors()"
  if(!is.list(x)) stop("`", what, "` must come from ", ctor, " or be a list.", call. = FALSE)
  known <- names(formals(fn))
  bad <- setdiff(names(x), known)
  if(length(bad)) stop("unknown ", what, " setting", if(length(bad) > 1L) "s", ": ",
    paste(bad, collapse = ", "), ". Known: ", paste(known, collapse = ", "), call. = FALSE)
  if(!inherits(x, c("bigIRT_control", "bigIRT_priors")))
    x <- do.call(fn, x)                     # validates choices the same way
  full <- bigIRT_constructor_defaults(fn)
  full[names(x)] <- x
  full
}

## Former options(bigIRT.*) names, and the argument that holds each setting.
## Settings are arguments, never options: an option is session state, which
## changes a fit without appearing in its call, so the fit cannot be
## reproduced from fit$call. A session that sets one is stopped rather than
## ignored in silence.
bigIRT_removed_options <- c(
  bigIRT.laplace_metric = "irtControl(metric = )",
  bigIRT.dense_metric_max_par = "irtControl(metricDenseMax = )",
  bigIRT.fisher_max_nnz = "irtControl(metricMaxNnz = )",
  bigIRT.corr_max = "irtControl(corrMax = )",
  bigIRT.corr_metric = "irtControl(corrMetric = )",
  bigIRT.agq_nodes3 = "irtControl(agqNodes3 = )",
  bigIRT.agq_default_inflate = "irtControl(agqInflate = )",
  bigIRT.laplace2_floor = "irtControl(laplace2Floor = )",
  bigIRT.agq_eb_rounds = "irtControl(ebayesRefine = )",
  bigIRT.runaway_slope = "irtControl(runawaySlope = )",
  bigIRT.runaway_probe_items = "irtControl(runawayProbeItems = )",
  bigIRT.saturation_floor = "irtControl(saturationFloor = )",
  bigIRT.certify_dense_max = "irtControl(certifyDenseMax = )",
  bigIRT.certify_escalate = "irtControl(certifyEscalate = )",
  bigIRT.checkpoint_compress = "improveModel(checkpointCompress = )",
  bigIRT.dense_impl = "nothing (the R assembly is a test oracle, the solvers' impl argument)",
  bigIRT.blockdiag_impl = "nothing (the R assembly is a test oracle, the solvers' impl argument)",
  bigIRT.score_repeat_cov = "nothing (it was a comparison switch)")

bigIRT_check_options <- function(){
  set <- grep("^bigIRT\\.", names(options()), value = TRUE)
  if(!length(set)) return(invisible(NULL))
  where <- ifelse(set %in% names(bigIRT_removed_options), bigIRT_removed_options[set],
    "nothing (no longer exists)")
  stop("bigIRT no longer reads options(bigIRT.*), and this session sets ",
    if(length(set) > 1L) "these" else "this", ":\n",
    paste0("  ", set, ": now ", where, collapse = "\n"),
    "\nUnset with options(", set[1], " = NULL).", call. = FALSE)
}

## Former fitIRT() arguments that are now fields of irtControl(), irtPriors()
## or `normalise`, and where each one is, for the error that names it.
bigIRT_moved_args <- c(
  iter = "control = irtControl(maxIter = )",
  tol = "control = irtControl(tol = )",
  laplaceOptimizer = "control = irtControl(optimizer = )",
  laplaceOuterIter = "control = irtControl(maxIter = )",
  laplaceTol = "control = irtControl(tol = )",
  laplaceGradTol = "control = irtControl(gradTol = )",
  laplaceTolScale = "control = irtControl(tolScale = )",
  laplacePolish = "control = irtControl(polish = )",
  laplacePersonTol = "control = irtControl(personTol = )",
  laplaceCertify = "control = irtControl(certify = )",
  laplaceJitter = "control = irtControl(jitter = )",
  laplaceCorrParam = "control = irtControl(corrParam = )",
  laplaceRefine = "control = irtControl(refine = )",
  agqNodes = "control = irtControl(agqNodes = )",
  agqPoints = "control = irtControl(agqPoints = )",
  laplaceKeepCovariance = "control = irtControl(keepCovariance = )",
  laplaceDiagnostics = "control = irtControl(diagnostics = )",
  laplacePlot = "control = irtControl(plot = )",
  laplacePlotEvery = "control = irtControl(plotEvery = )",
  ebayesMethod = "control = irtControl(ebayesMethod = )",
  ebayesIter = "control = irtControl(ebayesIter = )",
  ebayesCoarse = "control = irtControl(ebayesCoarse = )",
  ebayesMinSD = "control = irtControl(ebayesMinSD = )",
  ebayesmultiplier = "control = irtControl(ebayesMultiplier = )",
  invspAMeandat = "priors = irtPriors(Amean = )",
  invspASD = "priors = irtPriors(Asd = )",
  AMeanSD = "priors = irtPriors(AmeanSD = )",
  BMeandat = "priors = irtPriors(Bmean = )",
  BSD = "priors = irtPriors(Bsd = )",
  BMeanSD = "priors = irtPriors(BmeanSD = )",
  logitCMeandat = "priors = irtPriors(Cmean = )",
  logitCSD = "priors = irtPriors(Csd = )",
  logitCMeanSD = "priors = irtPriors(CmeanSD = )",
  logitDMeandat = "priors = irtPriors(Dmean = )",
  logitDSD = "priors = irtPriors(Dsd = )",
  logitDMeanSD = "priors = irtPriors(DmeanSD = )",
  AbilityMeandat = "priors = irtPriors(abilityMean = )",
  AbilitySD = "priors = irtPriors(abilitySD = )",
  AbilityMeanSD = "priors = irtPriors(abilityMeanSD = )",
  betaScale = "priors = irtPriors(betaSD = )",
  normaliseScale = "normalise = list(scale = )",
  normaliseMean = "normalise = list(mean = )")
