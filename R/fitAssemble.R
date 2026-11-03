## The parts of a fit fitIRT() assembles after the estimator has run, and
## the empirical-Bayes rounds around it, as functions of their own (they
## were its body until November 2026).

## Empirical Bayes: refit, update the prior hyperparameters from the fit,
## repeat until they stop moving. `fit_pass(state, sdat, final)` is one fit
## at the current hyperparameters; `rounds` is the most updates (0 for no
## empirical Bayes, which is then a single final pass). Returns the final
## pass, the prior precision it ran with, the updated prepared data and each
## round's record.
bigIRT_fit_ebayes <- function(state, sdat, fit_pass, rounds, method, multiplier, min_sd, trace){
  eb_rounds <- as.integer(rounds)
  eb_trace <- list()
  eb_prev_delta <- setNames(rep(NA_real_, 4L), c("B", "C", "D", "A"))
  eb_prev_sdat <- sdat
  eb_frozen <- character(0)
  for(eb_round in seq_len(eb_rounds + 1L)){
    pass <- fit_pass(state, sdat, final = !(eb_rounds > 0L && eb_round <= eb_rounds))
    directFit <- pass$fit
    priorPrecision <- pass$prior_precision

    if(eb_round > eb_rounds) break
    ## Training rows only. Every row used to go in here, so held-out responses
    ## added their design information to the hyperparameter update (their
    ## scores do not enter, which is why flipping them never showed it).
    ## (The pass's own row context: it depends on the data, which the
    ## rounds do not change, and not on the priors, which they do.)
    eb_rows <- directFit$row_context %||%
      bigIRT_laplace_row_context(sdat, rows = bigIRT_laplace_training_rows(sdat))
    eb_ctx <- bigIRT_laplace_item_context(sdat, row_context = eb_rows)
    eb_state <- directFit$state
    eb_theta <- directFit$eval$posterior$theta_mode
    eb_eff <- bigIRT_laplace_row_effective(state = eb_state, sdat = sdat,
      thetaBase = eb_theta, rows = eb_rows$rows, context = eb_rows)
    eb_before <- bigIRT_block_value(sdat, "sd", c("B", "C", "D", "A"))
    eb_prev_sdat <- sdat
    eb_upd <- if(identical(method, "laplace")){
      ## Laplace over the item block: a real objective in the hyperparameters
      ## rather than a moment rule, so it neither floors nor runs away.
      bigIRT_laplace_hyper_update(state = eb_state, sdat = sdat, context = eb_ctx,
        row_effective = eb_eff, row_context = eb_rows,
        posterior = directFit$eval$posterior, thetaBase = eb_theta,
        fixed = eb_frozen)
    } else {
      bigIRT_laplace_eb_update(state = eb_state, sdat = sdat, context = eb_ctx,
        row_effective = eb_eff, row_context = eb_rows, thetaBase = eb_theta,
        multiplier = multiplier, min_sd = min_sd)
    }
    sdat <- eb_upd$sdat
    eb_after <- bigIRT_block_value(sdat, "sd", c("B", "C", "D", "A"))
    eb_trace[[eb_round]] <- list(round = eb_round, before = eb_before, after = eb_after,
      iters = as.integer(directFit$optim$iter %||% NA_integer_))
    trace(1, sprintf("Empirical Bayes round %d: B %.3f->%.3f  logitC %.3f->%.3f  logitD %.3f->%.3f  invspA %.3f->%.3f",
      eb_round, eb_before[1], eb_after[1], eb_before[2], eb_after[2],
      eb_before[3], eb_after[3], eb_before[4], eb_after[4]))
    ## The next round starts from this one's estimates, person modes included.
    state <- eb_state
    state$AbilityBase <- eb_theta
    ## Each round maximises a proper objective, but against the fit from the
    ## round before, so this is a fixed-point iteration and individual blocks
    ## can stop contracting. A 4PL upper asymptote pinned by few responses
    ## does exactly that: its SD descends, turns, and climbs away while
    ## difficulty and discrimination are still converging nicely. Freeze only
    ## the block that reverses and let the others carry on.
    ## Reversal, not rate, is the signal. A converging block can take a bigger
    ## step than the one before -- difficulty ran 10 -> 1.93 -> 1.25 -> 0.78,
    ## converging the whole way -- so freezing on a grown step throws away
    ## good rounds. A block that has been shrinking and turns around is the
    ## one that is not going to settle.
    delta <- eb_after - eb_before
    rel_vec <- abs(delta) / pmax(abs(eb_before), 1e-8)
    names(rel_vec) <- names(delta) <- c("B", "C", "D", "A")
    reversed <- is.finite(eb_prev_delta) & sign(delta) != sign(eb_prev_delta) &
      rel_vec > 1e-3
    grew <- names(rel_vec)[reversed]
    if(length(grew)){
      trace(1, sprintf("Empirical Bayes: freezing %s at round %d (update reversed direction)",
        paste(grew, collapse = ", "), eb_round))
      for(nm in grew){
        fld <- bigIRT_item_blocks[[nm]][["sd"]]
        sdat[[fld]] <- eb_prev_sdat[[fld]]
      }
      eb_frozen <- union(eb_frozen, grew)
    }
    eb_prev_delta <- delta
    ## Settling early must not skip the final pass. Every empirical-Bayes
    ## round runs at a deliberately coarse tolerance -- `ebayesCoarse` times
    ## the requested one, a thousandfold by default -- because its only job is
    ## to give the hyperparameter step something to work from. The pass that
    ## follows the last update is the one whose estimates are returned, and it
    ## runs at the requested tolerance with the Newton polish. Breaking out
    ## here returned a fit optimised a thousand times too loosely and never
    ## polished, which left it just the wrong side of the gradient tolerance.
    ## Retiring the budget instead makes the next iteration that final pass.
    if(max(rel_vec[setdiff(names(rel_vec), eb_frozen)], 0) < 1e-3 ||
       length(eb_frozen) >= length(rel_vec)) eb_rounds <- eb_round
  }
  list(fit = directFit, prior_precision = priorPrecision, sdat = sdat, trace = eb_trace)
}

## A fit's convergence status (fit$laplaceStatus) from its final pass: the
## certificate's verdict where it reached one, the optimiser's own criteria
## otherwise, and what each part of the fit did. bigIRT_fit_status_finalise
## then adds what only the assembled fit knows.
bigIRT_fit_status <- function(directFit, sdat, estimator, optimizer, tolScale, gradTol,
                              maxIter, warm, estimateAbilityCorr, mapMarginal, seconds,
                              eb_trace, item_labels, scale_labels){
  isMAP <- identical(estimator, "map")
  direct_terminate <- if(!is.null(directFit$optim$terminate$what)) as.character(directFit$optim$terminate$what) else "unknown"
  ## The tolerance applies to a gradient measured against the objective, not
  ## to a raw norm whose size tracks the number of items and responses.
  directTolScale <- match.arg(tolScale, c("relative", "per_obs"))
  directGradDenom <- switch(directTolScale,
    relative = max(1, abs(if(!is.null(directFit$optim$logLik)) directFit$optim$logLik else 1)),
    per_obs  = max(1, as.numeric(sdat$Nobs)))
  directGradScaled <- directFit$optim$masked_grad_norm / max(1, directGradDenom)
  ## The Fisher-shaped optimiser stops on the predicted gain, in nats, which
  ## is the scale-free criterion; a scaled gradient norm is not, and can sit
  ## just above gradTol at a point with 1e-4 nats left to gain.
  ## "noise_floor" is the same verdict reached when the line search can no
  ## longer resolve the objective's own warm-start noise.
  gain_converged <- identical(optimizer, "fisher") &&
    direct_terminate %in% c("gain", "noise_floor")
  strict_direct <- isTRUE(directGradScaled < gradTol) || gain_converged
  ## Where the curvature certificate reached a verdict (R/certify.R), it
  ## decides `converged`: the rules above are estimates of the same quantity
  ## and cannot see a transform that has gone flat. NA keeps them.
  certificate <- directFit$optim$certificate
  cert_converged <- if(is.null(certificate)) NA else bigIRT_certificate_converged(certificate$status)
  ## Item parameters that have run off along their item's own ray
  ## (R/certify.R): the certificate's table, which also says what pulling
  ## each item back gained, or the backend's screen where no certificate
  ## reached one. NULL when nothing ran off.
  diverged <- certificate$diverged
  if(is.null(diverged) && length(directFit$optim$runaway$item))
    diverged <- cbind(bigIRT_runaway_named(directFit$optim$runaway, sdat$Nscales,
      item_labels, scale_labels)[,
      c("item", "parameter", "value")], pullback_gain = NA_real_)
  ## A single scaled norm sums over every parameter, so it cannot say which
  ## block is responsible and it hides one stuck parameter among thousands.
  ## It also lets a small block with a naturally larger gradient dominate the
  ## whole criterion.  The gate stays as it is -- changing it would move every
  ## existing fit -- but the shape of the gradient is recorded, and the case
  ## that actually caused trouble is flagged: a handful of parameters holding
  ## most of the norm.
  dgrad <- directFit$optim$grad
  dlay <- directFit$optim$layout
  block_tab <- NULL; block_imbalance <- FALSE
  if(length(dgrad) && !is.null(dlay)){
    sl <- dlay[vapply(dlay, length, integer(1)) > 0L]
    if(length(sl)){
      bn <- vapply(sl, function(i) sum(dgrad[i]^2), numeric(1))
      block_tab <- data.frame(block = names(sl),
        n = vapply(sl, length, integer(1)),
        norm = sqrt(bn),
        max_abs = vapply(sl, function(i) max(abs(dgrad[i])), numeric(1)),
        share = if(sum(bn) > 0) bn / sum(bn) else bn * 0,
        row.names = NULL, stringsAsFactors = FALSE)
      ## Share alone is not the diagnosis. Once the fit is at its optimum the
      ## polish has driven the item blocks to nearly zero, so whatever it does
      ## not touch holds most of a negligible total -- true, and meaningless.
      ## Imbalance is only worth flagging when it is what stopped the fit.
      block_imbalance <- !isTRUE(strict_direct) &&
        any(block_tab$share > 0.5 & block_tab$n < 0.05 * length(dgrad))
    }
  }
  list(
    estimator = estimator,
    ## The certificate's verdict when it reached one (R/certify.R), the
    ## optimiser's own labels otherwise.
    converged = if(is.na(cert_converged)) strict_direct && is.null(diverged) else cert_converged,
    reason = if(!is.na(cert_converged)) certificate$status else
      if(!is.null(diverged)) "diverged" else
      if(gain_converged) "predicted_gain" else
      if(isTRUE(strict_direct)) "approx_gradient" else
      if(direct_terminate %in% c("linesearch_failed", "not_descent")) "linesearch_failed" else
      "max_iter",
    certificate = certificate,
    diverged = diverged,
    outer_iters = if(!is.null(directFit$optim$iter)) directFit$optim$iter else max(2L, as.integer(maxIter)),
    beta_frozen = bigIRT_laplace_beta_frozen(sdat, directFit$optim$layout),
    initialized_from = if(warm) "startFrom" else "prior",
    gradient_type = if(isMAP) "map_envelope" else
      if(!is.null(directFit$optim$refine)) "agq_fisher_identity" else
      "mode_adjusted_laplace_item_gradient",
    estimated_corr = estimateAbilityCorr,
    last_item_grad_norm = directFit$optim$masked_grad_norm,
    last_item_grad_scaled = directGradScaled,
    max_abs_grad = if(length(dgrad)) max(abs(dgrad)) else NA_real_,
    rms_grad = if(length(dgrad)) sqrt(mean(dgrad^2)) else NA_real_,
    gradient_blocks = block_tab,
    block_imbalance = block_imbalance,
    polish_steps = if(!is.null(directFit$optim$polish$steps)) directFit$optim$polish$steps else 0L,
    polish_gain = if(!is.null(directFit$optim$polish$gain)) directFit$optim$polish$gain else 0,
    item_prior_value = if(!is.null(directFit$eval$prior$value))
      as.numeric(directFit$eval$prior$value) else NA_real_,
    ## log|P0| of the ability prior the objective was evaluated with, for
    ## logLik()'s normalising constant: normalise = TRUE rewrites
    ## abilityPrior$precision for the new metric, and reading the constant
    ## from there moved logLik() under a pure reparameterisation.
    ability_prior_logdet = as.numeric(determinant(as.matrix(directFit$eval$prior_mats$precision),
      logarithm = TRUE)$modulus),
    ## The objective `logLik` (and fit$optim$logLik) is the value of: "map"
    ## for the joint posterior, "agq" or "laplace2" when a Laplace fit was
    ## refined (laplaceRefine), "laplace" otherwise. For a refined fit
    ## laplace_logLik is the Laplace objective at the Laplace optimum the
    ## refinement started from.
    marginal = if(isMAP) "map" else
      if(!is.null(directFit$optim$refine) && !isTRUE(directFit$optim$refine$reverted))
      directFit$optim$refine$approx else "laplace",
    ## MAP only: the marginal log-likelihood at the MAP estimates (see
    ## above), the item prior density it includes, and the approximation.
    marginal_logLik = mapMarginal$value,
    marginal_item_prior = mapMarginal$item_prior,
    marginal_approx = mapMarginal$approx,
    ## Persons whose curvature was clipped to positive semidefinite at the
    ## fitted point (each is counted by the mode solve, and by the Laplace
    ## item kernel when that runs).
    clipped_partial = if(isMAP) NA_integer_ else
      as.integer(directFit$optim$clip_final[["partial"]] %||% NA_integer_),
    clipped_full = if(isMAP) NA_integer_ else
      as.integer(directFit$optim$clip_final[["full"]] %||% NA_integer_),
    agq_rule = if(!is.null(directFit$optim$refine)) directFit$optim$refine$rule else NULL,
    ## Persons where the second-order correction itself (not the mode
    ## solve) was skipped, e.g. for a numerically unusable local expansion.
    ## NA when laplace2 did not run at all (no refinement, or agq instead).
    laplace2_skipped = directFit$eval$laplace2_skipped,
    laplace_logLik = if(isMAP) NA_real_ else
      if(!is.null(directFit$optim$refine)) directFit$optim$refine$laplace_value else directFit$eval$value,
    refine = directFit$optim$refine,
    item_grad_denominator = directGradDenom,
    last_outer_seconds = seconds,
    ebayes_rounds = length(eb_trace),
    ebayes_iters = sum(vapply(eb_trace, function(z) z$iters, integer(1)), na.rm = TRUE) +
      as.integer(directFit$optim$iter %||% 0L),
    optimizer_terminate = direct_terminate,
    optimizer_terminate_value = if(!is.null(directFit$optim$terminate$val)) directFit$optim$terminate$val else NA_real_,
    ## Which curvature shaped the Fisher optimiser: "dense", "blockdiag", or
    ## NA when the mize path ran.
    optimizer_metric = if(!is.null(directFit$optim$metric)) as.character(directFit$optim$metric) else NA_character_
  )
}

## The optimiser's history as fit$laplaceDiagnostics (one row per objective
## evaluation; a single summary row when none was kept), drawn when `plot`.
bigIRT_fit_diagnostics <- function(fit, directFit, finalPosterior, seconds, direct_terminate, plot){
  if(length(directFit$history)){
    fit$laplaceDiagnostics <- data.table::rbindlist(directFit$history, fill = TRUE)
  } else {
    fit$laplaceDiagnostics <- data.table::data.table(
      outerIter = 1L,
      objective = directFit$eval$value,
      relativeImprove = NA_real_,
      itemStepRms = NA_real_,
      personStepRms = NA_real_,
      itemGradNorm = directFit$optim$masked_grad_norm,
      meanPosteriorSD = if("covariance" %in% names(finalPosterior)) mean(bigIRT_posterior_sd_vector(finalPosterior$covariance), na.rm = TRUE) else NA_real_,
      maxPosteriorSD = if("covariance" %in% names(finalPosterior)) max(unlist(lapply(seq_len(dim(finalPosterior$covariance)[3]), function(ii) sqrt(pmax(diag(finalPosterior$covariance[,,ii]), 0)))), na.rm = TRUE) else NA_real_,
      personConverged = all(finalPosterior$converged),
      itemStepSec = seconds,
      objectiveEvalSec = NA_real_,
      outerIterSec = seconds,
      itemTargetEvals = directFit$optim$target_evals,
      itemMaskedGradNorm = directFit$optim$masked_grad_norm,
      optimizerIter = if(!is.null(directFit$optim$iter)) directFit$optim$iter else NA_integer_,
      optimizerTerminate = direct_terminate,
      optimizerTerminateValue = if(!is.null(directFit$optim$terminate$val)) directFit$optim$terminate$val else NA_real_,
      personMeanNiter = mean(finalPosterior$niter, na.rm = TRUE),
      personMaxNiter = max(finalPosterior$niter, na.rm = TRUE)
    )
  }
  if(isTRUE(plot)){
    try({
      bigIRT_plot_laplace_diag_df(fit$laplaceDiagnostics)
      bigIRT_refresh_plot_device()
    }, silent = TRUE)
  }
  fit
}

## normalise = TRUE: the item and person parameters re-expressed on a
## metric with latent mean `normaliseMean` and SD `normaliseScale`, and the
## fit marked as such.
bigIRT_fit_normalise <- function(fit, normaliseScale, normaliseMean){
  ## Marked, because the optimiser's state, the certificate and anything
  ## computed from them (itemInformation) stay on the fitted metric.
  fit$normalised <- TRUE
  ## Standardise by the latent distribution of the fitted metric (posterior
  ## modes plus posterior variance), not by the spread of the point
  ## estimates, which are shrunk: that flattened the discriminations by
  ## about a fifth at ten responses per person, on a metric the ability prior
  ## had already fixed. Falls back to the point estimates when the fit kept
  ## no posterior precision.
  latentMoments <- bigIRT_latent_moments(fit)
  if(!is.null(dim(fit$pars$A)) && length(dim(fit$pars$A)) == 2 && ncol(fit$pars$A) > 1){
    abilityCorrNorm <- NULL
    if(!is.null(fit$abilityPrior$corr)) abilityCorrNorm <- fit$abilityPrior$corr
    normpars <- normaliseMIRT(
      B = fit$pars$B,
      Ability = fit$pars$Ability,
      A = fit$pars$A,
      AbilityCorr = abilityCorrNorm,
      normaliseScale = normaliseScale,
      normaliseMean = normaliseMean,
      AbilitySD = latentMoments$sd,
      AbilityMean = latentMoments$mean
    )
    ## In place, so the item and person labels stay: assigning the
    ## returned vector left pars$B unnamed, and itemPars, scoreTest and
    ## improveModel then labelled the items 1..J.
    fit$pars$Ability[] <- normpars$Ability
    fit$pars$B[] <- normpars$B
    fit$pars$A[] <- normpars$A

    ## The abilities moved as theta' = ((theta - center) inv_chol + shift)
    ## sign rotation (normaliseMIRT); the rest of the person side follows.
    SR <- diag(normpars$sign, ncol(fit$pars$Ability)) %*% normpars$rotation
    fit <- bigIRT_normalise_person_side(fit, center = normpars$center,
      M = normpars$inv_chol %*% SR / normpars$global_scale,
      shift = as.numeric(normpars$latent_shift %*% SR))
    if(!is.null(fit$abilityPrior)){
      ## The normalised metric's latent SDs are normaliseScale by
      ## construction; the spread of the transformed point estimates is
      ## smaller and is not the latent quantity.
      fit$abilityPrior$sd <- rep(normaliseScale, ncol(fit$pars$Ability))
      ## Preserve what the model estimated before overwriting it.
      ##
      ## The line below replaces the latent correlation with the empirical
      ## correlation of the fitted ability point estimates. Those are not the
      ## same quantity: point estimates are attenuated by their own
      ## estimation error, so the empirical value is a lower bound on the
      ## latent one. With normalise = TRUE the estimated correlation was
      ## therefore unreachable from the returned object, which is how a
      ## Mindsteps fit came to report .320 for both.
      if(!is.null(fit$abilityPrior$corr))
        fit$abilityPrior$corr_latent <- as.matrix(fit$abilityPrior$corr)
      fit$abilityPrior$corr <- stats::cor(fit$pars$Ability, use = "pairwise.complete.obs")
      fit$abilityPrior$precision <- solve(
        diag(fit$abilityPrior$sd, ncol(fit$pars$Ability)) %*%
          fit$abilityPrior$corr %*%
          diag(fit$abilityPrior$sd, ncol(fit$pars$Ability)) +
          diag(1e-8, ncol(fit$pars$Ability))
      )
    }
  } else {
    ## One dimension (the branch above takes every fit with more).
    a_scale <- as.numeric(fit$pars$A[, 1])
    normpars <- normaliseIRT(B = as.numeric(fit$pars$B), Ability = fit$pars$Ability[, 1],
      A = a_scale, normaliseScale = normaliseScale, normaliseMean = normaliseMean,
      AbilitySD = latentMoments$sd[1], AbilityMean = latentMoments$mean[1])
    fit$pars$Ability[, 1] <- normpars$Ability
    fit$pars$B[] <- normpars$B
    fit$pars$A[, 1] <- normpars$A
    fit <- bigIRT_normalise_person_side(fit, center = normpars$center,
      M = 1 / normpars$scale, shift = normaliseMean)
    if(!is.null(fit$abilityPrior)){
      ## As in more dimensions: the normalised latent SD is normaliseScale.
      fit$abilityPrior$sd <- normaliseScale
      fit$abilityPrior$precision <- matrix(1 / normaliseScale^2, 1, 1)
    }
  }
  fit
}

## The fit's tables: itemPars and personPars in the caller's labels (`item`
## and `id` are the column names given to fitIRT), the covariate effects,
## raw and standardised, and the row-level effective parameters.
## Posterior SDs (N x K) from a K x K x N precision array: sqrt(diag(P^-1))
## for each person. In one dimension that is 1 / sqrt(P), which is exactly
## what solve() gave; beyond it a native loop, since an R loop of solve()
## over persons cost a second per 100,000 of them.
bigIRT_precision_sd <- function(P){
  if(dim(P)[1] == 1L) return(matrix(sqrt(1 / as.numeric(P)), ncol = 1L))
  storage.mode(P) <- "double"
  .Call(`_bigIRT_precision_sd_cpp_impl`, P)
}

bigIRT_fit_tables <- function(fit, itemSetup, item, id, pl, item_pred_names, person_pred_names, preds){
  ###compute some output details
  itemA <- if(!is.null(dim(fit$pars$A)) && length(dim(fit$pars$A)) == 2){
    fit$pars$A[cbind(seq_len(nrow(fit$pars$A)), itemSetup$scale)]
  } else {
    fit$pars$A
  }
  item_labels <- rownames(fit$pars$B)
  if(is.null(item_labels) || length(item_labels) == 0L){
    item_labels <- rownames(fit$pars$A)
  }
  if(is.null(item_labels) || length(item_labels) == 0L){
    item_labels <- names(fit$pars$B)
  }
  if(is.null(item_labels) || length(item_labels) == 0L){
    item_labels <- as.character(unique(itemSetup$original))
  }
  fit$itemPars <- data.frame(item=item_labels,A=itemA,B=fit$pars$B,C=fit$pars$C,D=fit$pars$D)
  colnames(fit$itemPars)[1] <- item
  if(!is.null(dim(fit$pars$A)) && length(dim(fit$pars$A)) == 2 && ncol(fit$pars$A) > 1){
    loadingCols <- as.data.frame(fit$pars$A)
    colnames(loadingCols) <- paste0("A_", colnames(fit$pars$A))
    fit$itemPars <- cbind(fit$itemPars, loadingCols)
  }
  if(length(item_pred_names)>0){
    colnames(fit$pars$itemPredsMean) <- item_pred_names
    fit$itemPars <- cbind(fit$itemPars, fit$pars$itemPredsMean)
  }

  ## Person posterior SDs from the per-person posterior precision, which every
  ## fit keeps (the curvature at the person's mode, conditional on the item
  ## parameters, by either estimator). They used to come only from the
  ## covariance, kept with irtControl(keepCovariance = TRUE) (or set by the
  ## empirical-Bayes rounds), so a fit with ebayes = FALSE -- what the paper
  ## recommends -- returned no _SD columns at all. Under normalise = TRUE
  ## they are on the normalised metric (bigIRT_normalise_person_side).
  if(is.null(fit$pars$sAbilitySD) &&
     !is.null(fit$personPosterior$precision)){
    P <- fit$personPosterior$precision; K <- ncol(as.matrix(fit$pars$Ability))
    if(length(dim(P)) == 3L && dim(P)[1] == K && dim(P)[3] == nrow(as.matrix(fit$pars$Ability)))
      fit$pars$sAbilitySD <- bigIRT_precision_sd(P)
  }
  fit$personPars <- data.frame(id=rownames(fit$pars$Ability),fit$pars$Ability)
  colnames(fit$personPars)[1] = id
  if(!is.null(fit$pars$sAbilitySD)){
    abilitySD <- fit$pars$sAbilitySD
    if(is.null(dim(abilitySD))) abilitySD <- matrix(abilitySD, ncol = ncol(fit$pars$Ability))
    colnames(abilitySD) <- paste0(colnames(fit$pars$Ability), "_SD")
    fit$personPars <- cbind(fit$personPars, abilitySD)
  }
  if(length(person_pred_names)>0){
    colnames(fit$pars$personPredsMean) <- person_pred_names
    fit$personPars <- cbind(fit$personPars, fit$pars$personPredsMean)
  }

  ###Covariate effect summary
  fit$covariateEffects <- list()
  if(fit$prepared$NpersonPreds > 0){
    colnames(fit$pars$Abilitybeta) <- person_pred_names
    fit$covariateEffects$Ability <- fit$pars$Abilitybeta
    ## Standardised by the latent SD (posterior modes plus posterior
    ## variance), as normalise is. The SD of the shrunk point estimates is
    ## smaller -- .75 against .98 at ten responses a person -- and divided
    ## into the coefficient it inflated the standardised effect by as much.
    lmom <- bigIRT_latent_moments(fit)
    ability_sd <- if(!is.null(lmom)) lmom$sd else apply(as.matrix(fit$pars$Ability), 2, sd)
    ability_sd[!is.finite(ability_sd) | ability_sd == 0] <- 1
    pred_sd <- bigIRT_col_sd(fit$prepared$personPreds, seq_len(ncol(fit$prepared$personPreds)))
    fit$covariateEffects$AbilityStd <- sweep(fit$pars$Abilitybeta, 1, ability_sd, "/")
    fit$covariateEffects$AbilityStd <- sweep(fit$covariateEffects$AbilityStd, 2, pred_sd, "*")
  }
  if(fit$prepared$NAitemPreds > 0 && pl > 1){
    dimnames(fit$pars$Abeta)[[2]] <- (preds$A)
    fit$covariateEffects$A <- fit$pars$Abeta
    ## Over the loadings the model has, not the structural zeros of a
    ## multidimensional loading matrix, which used to be counted in.
    a_live <- as.numeric(fit$pars$A); a_live <- a_live[is.finite(a_live) & a_live != 0]
    fit$covariateEffects$AStd <- t(t(fit$pars$Abeta) * bigIRT_col_sd(fit$prepared$itemPreds, fit$prepared$AitemPreds) / sd(a_live))
  }
  if(fit$prepared$NBitemPreds > 0){
    dimnames(fit$pars$Bbeta)[[2]] <- (preds$B)
    fit$covariateEffects$B<- fit$pars$Bbeta
    fit$covariateEffects$BStd <- t(t(fit$pars$Bbeta) * bigIRT_col_sd(fit$prepared$itemPreds, fit$prepared$BitemPreds) / sd(fit$pars$B))
  }
  if(fit$prepared$NCitemPreds > 0 && pl > 2){
    dimnames(fit$pars$Cbeta)[[2]] <- (preds$C)
    fit$covariateEffects$C<- fit$pars$Cbeta
    fit$covariateEffects$CStd <- t(t(fit$pars$Cbeta) * bigIRT_col_sd(fit$prepared$itemPreds, fit$prepared$CitemPreds) / sd(fit$pars$C))
  }
  if(fit$prepared$NDitemPreds > 0 && pl > 3){
    dimnames(fit$pars$Dbeta)[[2]] <- (preds$D)
    fit$covariateEffects$D<- fit$pars$Dbeta
    fit$covariateEffects$DStd <- t(t(fit$pars$Dbeta) * bigIRT_col_sd(fit$prepared$itemPreds, fit$prepared$DitemPreds) / sd(fit$pars$D))
  }

  if(all(c("b_row", "c_row", "d_row", "row_loadings") %in% names(fit$pars))){
    fit$rowEffective <- list(
      id = fit$prepared$id,
      theta_mean = fit$pars$Ability,
      b = fit$pars$b_row,
      c = fit$pars$c_row,
      d = fit$pars$d_row,
      loadings = fit$pars$row_loadings,
      source = "fit"
    )
  }
  fit
}
