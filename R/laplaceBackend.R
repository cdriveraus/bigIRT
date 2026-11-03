
## The Laplace approximation uses the OBSERVED curvature at the person mode:
## the actual second derivative of the log posterior, not Fisher information.
## Fisher was selectable via laplaceInfo until September 2026 and is not any
## more -- there was no regime in which it was the right choice here, and it
## made the item gradient miss the true total derivative by 1e-3 to 4e-2 for
## the 3PL and 4PL (the 2PL is exact either way, which is why it went unseen
## for so long). See the note at the top of src/laplace_backend.cpp and
## tests/testthat/test-laplace-direct-gradients.R.
##
## Fisher information is still used, and must be: the Newton step uses it,
## and that is what guarantees a positive definite step away from the mode.
##
## This file holds the objective and its pieces: the kernel wrappers, the
## prior, the person and row terms, and the item and ability-side gradients.
## The parameter layout is in R/laplaceLayout.R, the optimisation driver in
## R/laplaceFit.R, the empirical-Bayes updates in R/laplaceEB.R.

## Counts of persons whose data curvature was clipped to positive
## semidefinite, since the last reset. "full" means every eigenvalue was
## clipped, so log|H| is exactly constant in the item parameters and zeroing
## its gradient contribution is exact -- always the case when K = 1.
## "partial" needs K > 1 and is the only case where that zeroing is an
## approximation, so fitIRT reports it rather than passing over it.
bigIRT_laplace_clip_counts <- function(reset = FALSE)
  .Call(`_bigIRT_laplace_clip_counts_cpp_impl`, as.logical(reset))

## Raw row terms, for the tests only.
bigIRT_laplace_row_terms_debug <- function(y, eta, c, d = 1)
  .Call(`_bigIRT_laplace_row_terms_debug_cpp_impl`,
        as.numeric(y), as.numeric(eta), as.numeric(c), as.numeric(d))

## Pass an array through when it is already in the form .Call needs.
##
## The item context stores A_ref as an integer matrix of exactly
## the right shape, but the wrapper below rebuilt them with
## matrix(as.integer(x), nrow, ncol) on every call: as.integer() drops the dims
## and allocates, then matrix() allocates again. Two full copies of an
## Nobs-by-K integer array, per objective evaluation, for no change in value.
## On a fit with 6.5 million training rows and two dimensions that is around
## 200 MB of copying per evaluation, single-threaded, in front of the parallel
## kernel -- which is why the parallel share looked poor while .Call itself was
## a steady two thirds of the profile.
## The same for a double array: as.numeric() drops the dims and so copies a
## K x K x N precision array on every call, where the kernels take it as is.
bigirt_dbl <- function(x) if(is.double(x)) x else as.numeric(x)

bigirt_int_matrix <- function(x, nr, nc){
  if(is.integer(x) && is.matrix(x) && nrow(x) == nr && ncol(x) == nc) return(x)
  matrix(as.integer(x), nrow = nr, ncol = nc)
}

## Which free loadings take the identity link (fitIRT's signedLoadings), as
## one integer per free loading in the order of invspApars: 1 for the identity,
## 0 for softplus. Every kernel that forms a loading or its derivative is handed
## this vector explicitly; see the note on the link at the top of
## src/laplace_backend.cpp. `sdat$signedA`, one entry per item-by-scale cell in
## the order of fixedAlog, exists only on fits that asked for signed loadings,
## so standata from any other fit -- including every fit made before the
## option existed -- reads as all softplus.
bigIRT_laplace_signed_A <- function(sdat){
  nfree <- max(0L, as.integer(sdat$NitemScales) - as.integer(sdat$NfixedA))
  s <- sdat$signedA
  if(is.null(s)) return(integer(nfree))
  out <- as.integer(s[as.integer(sdat$fixedAlog) == 0L])
  if(length(out) != nfree) stop("sdat$signedA does not match the free loadings.", call. = FALSE)
  out
}

## The same as an Nitems x Nscales logical matrix, or NULL when nothing is
## signed. Row-major like a_matrix_to_vector(), which is how signedA was built.
bigIRT_signed_loading_matrix <- function(sdat){
  s <- sdat$signedA
  if(is.null(s) || !any(as.integer(s) == 1L)) return(NULL)
  matrix(as.integer(s) == 1L, nrow = as.integer(sdat$Nitems),
    ncol = as.integer(sdat$Nscales), byrow = TRUE)
}

## Which row of a block's coefficient matrix each response uses: its own
## parameter's with item-specific betas, the one shared row otherwise, 0 where
## the parameter is fixed or the block has no predictors. Worked out where it
## is needed: the row context used to store it per response, Nobs x (K + 3)
## integers (about 1.9 GB at 80 million responses) that the kernels never read.
bigIRT_beta_row <- function(ref, sdat, block){
  if(!isTRUE(as.integer(sdat[[paste0("N", block, "itemPreds")]]) > 0L)) return(integer(length(ref)))
  if(identical(as.integer(sdat$itemSpecificBetas)[1], 1L)) as.integer(ref) else as.integer(ref > 0L)
}

bigIRT_laplace_direct_block_fg_cpp_impl <- function(id, score, theta_init,
  person_pred, fixed_ability, fixed_ability_value,
  A_ref, A_fixed_value, A_pred, A_signed,
  B_ref, B_fixed_value, B_pred,
  C_ref, C_fixed_value, C_pred,
  D_ref, D_fixed_value, D_pred,
  Abilitybeta, invspApars, invspAbeta, Bpars, Bbeta, logitCpars, logitCbeta, logitDpars, logitDbeta,
  prior_mean, prior_precision, free_mask,
  jitter, max_attempts, max_iter, tol, keep_covariance = FALSE, grain_size = 64L,
  want_row_effective = FALSE,
  person_row_order = integer(0), person_row_start = integer(0)){
  .Call(
    `_bigIRT_laplace_direct_block_fg_cpp_impl`,
    as.integer(id),
    as.integer(score),
    as.matrix(theta_init),
    as.matrix(person_pred),
    bigirt_int_matrix(fixed_ability, nrow(person_pred), ncol(theta_init)),
    as.matrix(fixed_ability_value),
    bigirt_int_matrix(A_ref, nrow(person_pred), ncol(theta_init)),
    as.matrix(A_fixed_value),
    as.matrix(A_pred),
    as.integer(A_signed),
    as.integer(B_ref),
    as.numeric(B_fixed_value),
    as.matrix(B_pred),
    as.integer(C_ref),
    as.numeric(C_fixed_value),
    as.matrix(C_pred),
    as.integer(D_ref),
    as.numeric(D_fixed_value),
    as.matrix(D_pred),
    as.matrix(Abilitybeta),
    as.numeric(invspApars),
    as.matrix(invspAbeta),
    as.numeric(Bpars),
    as.matrix(Bbeta),
    as.numeric(logitCpars),
    as.matrix(logitCbeta),
    as.numeric(logitDpars),
    as.matrix(logitDbeta),
    as.matrix(prior_mean),
    prior_precision,
    bigirt_int_matrix(free_mask, nrow(theta_init), ncol(theta_init)),
    as.numeric(jitter),
    as.integer(max_attempts),
    as.integer(max_iter),
    as.numeric(tol),
    as.logical(keep_covariance),
    as.integer(grain_size),
    as.logical(want_row_effective)[1],
    ## The row context's person index (bigirt_obsindex.h), or empty to have
    ## the kernel build it.
    as.integer(person_row_order), as.integer(person_row_start)
  )
}

## Build a dense prior covariance/precision pair from fixed marginal SDs and a
## candidate correlation matrix. Inputs: standata plus optional corr override.
## Returns the subject-replicated precision array and the shared KxK matrices;
## mutates nothing.
bigIRT_laplace_prior_mats <- function(sdat, AbilityCorr = sdat$AbilityCorr, jitter = 1e-8){
  priorSD <- pmax(as.numeric(sdat$AbilitySD), jitter)
  scaleMat <- diag(priorSD, length(priorSD))
  corr <- as.matrix(AbilityCorr)
  cov <- scaleMat %*% corr %*% scaleMat
  prec <- solve(cov + diag(jitter, nrow(cov)))
  list(
    corr = corr,
    covariance = cov,
    precision = prec,
    precision_array = bigIRT_prior_precision_array(prec, Nsubs = sdat$Nsubs, K = sdat$Nscales)
  )
}

bigIRT_laplace_corr_grad_cpp_impl <- function(theta_mode, covariance, precision,
  prior_mean, ability_sd, corr_par, logdet_slope, corr_paramization = 0L, jitter = 1e-8,
  covariance_adj = covariance){
  .Call(
    `_bigIRT_laplace_corr_grad_cpp_impl`,
    as.matrix(theta_mode),
    covariance,
    covariance_adj,
    precision,
    as.numeric(prior_mean),
    as.numeric(ability_sd),
    as.numeric(corr_par),
    as.matrix(logdet_slope),
    as.integer(corr_paramization),
    as.numeric(jitter)
  )
}

bigIRT_laplace_clamp <- function(x, lo = 1e-6, hi = 1 - 1e-6){
  pmin(pmax(x, lo), hi)
}

bigIRT_laplace_corr_param_code <- function(paramization = c("normalized_chol", "cpc")){
  switch(match.arg(paramization), normalized_chol = 0L, cpc = 1L)
}

## Convert an unconstrained packed lower-triangle vector into a valid SPD
## correlation matrix using a normalized Cholesky factor with unit diagonal.
## Inputs: packed free parameters and target dimension K. Returns a KxK
## correlation matrix; mutates nothing.
bigIRT_laplace_corr_from_packed <- function(par, K,
  paramization = c("normalized_chol", "cpc")){
  paramization <- match.arg(paramization)
  if(K <= 1L) return(diag(1, K))
  if(identical(paramization, "cpc")){
    raw <- tanh(as.numeric(par))
    L <- diag(0, K)
    L[1, 1] <- 1
    idx <- 1L
    for(i in 2:K){
      row_raw <- raw[idx:(idx + i - 2L)]
      prod_term <- 1
      for(j in 1:(i - 1L)){
        if(j > 1L) prod_term <- prod_term * sqrt(pmax(1 - row_raw[j - 1L]^2, 1e-12))
        L[i, j] <- row_raw[j] * prod_term
      }
      L[i, i] <- prod(sqrt(pmax(1 - row_raw^2, 1e-12)))
      idx <- idx + i - 1L
    }
    return(tcrossprod(L))
  }
  L <- diag(1, K)
  idx <- 1L
  for(i in 2:K){
    for(j in 1:(i - 1L)){
      L[i, j] <- par[idx]
      idx <- idx + 1L
    }
  }
  S <- tcrossprod(L)
  s <- sqrt(pmax(diag(S), 1e-12))
  sweep(sweep(S, 1, s, "/"), 2, s, "/")
}

## Pack the free lower-triangle of a correlation-generating Cholesky factor.
## Inputs: a KxK correlation matrix. Returns the unconstrained vector used by
## `bigIRT_laplace_corr_from_packed()`.
bigIRT_laplace_pack_corr <- function(corr,
  paramization = c("normalized_chol", "cpc")){
  paramization <- match.arg(paramization)
  K <- nrow(corr)
  if(K <= 1L) return(numeric())
  L <- t(chol(corr))
  if(identical(paramization, "cpc")){
    out <- numeric(K * (K - 1L) / 2L)
    idx <- 1L
    for(i in 2:K){
      prefix_prod <- 1
      for(j in 1:(i - 1L)){
        raw_ij <- L[i, j] / pmax(prefix_prod, 1e-12)
        raw_ij <- bigIRT_laplace_clamp(raw_ij, lo = -0.999999, hi = 0.999999)
        out[idx] <- atanh(raw_ij)
        prefix_prod <- prefix_prod * sqrt(pmax(1 - raw_ij^2, 1e-12))
        idx <- idx + 1L
      }
    }
    return(out)
  }
  for(i in seq_len(K)){
    L[i,] <- L[i,] / pmax(L[i, i], 1e-12)
  }
  out <- numeric(K * (K - 1L) / 2L)
  idx <- 1L
  for(i in 2:K){
    for(j in 1:(i - 1L)){
      out[idx] <- L[i, j]
      idx <- idx + 1L
    }
  }
  out
}

bigIRT_laplace_subject_grain <- function(nsubs, cores, chunks_per_core = 8L){
  cores <- max(1L, as.integer(cores)[1])
  nsubs <- max(1L, as.integer(nsubs)[1])
  target_chunks <- max(1L, cores * as.integer(chunks_per_core)[1])
  min(nsubs, max(1L, ceiling(nsubs / target_chunks)))
}

## Build a direct, prior-anchored initial state for the Laplace path.
## Inputs: standata only; no JML fit required.
## Returns: a complete state list matching the Laplace backend contract;
## mutates nothing.
bigIRT_laplace_initial_state <- function(sdat, eps = 1e-6,
  corr_paramization = c("normalized_chol", "cpc")){
  corr_paramization <- match.arg(corr_paramization)
  abilityBase <- matrix(as.numeric(sdat$Abilitydata), nrow = sdat$Nsubs, ncol = sdat$Nscales)
  abilityMean <- rep(0, sdat$Nscales)

  freeAbility <- which(sdat$fixedAbilityLogical == 0L)
  if(length(freeAbility)) abilityBase[freeAbility] <- 0

  freeA <- max(0L, sdat$NitemScales - sdat$NfixedA)
  freeB <- max(0L, sdat$Nitems - sdat$NfixedB)
  freeC <- max(0L, sdat$Nitems - sdat$NfixedC)
  freeD <- max(0L, sdat$Nitems - sdat$NfixedD)
  A_beta_rows <- if(sdat$itemSpecificBetas == 1L) max(1L, freeA) else 1L
  item_beta_rows <- function(freeN) if(sdat$itemSpecificBetas == 1L) max(1L, freeN) else 1L

  state <- list(
    AbilityBase = abilityBase,
    AbilityMean = if(sdat$fixedAbilityMean == 0L) abilityMean else as.numeric(sdat$AbilityMeandat),
    AbilityCorr = as.matrix(sdat$AbilityCorr),
    laplaceCorrParam = corr_paramization,
    AbilityCorrPars = if(sdat$Nscales > 1L) bigIRT_laplace_pack_corr(as.matrix(sdat$AbilityCorr), paramization = corr_paramization) else numeric(),
    Abilitybeta = matrix(0, nrow = sdat$Nscales, ncol = sdat$NpersonPreds),
    Bpars = rep(0, freeB),
    BMean = if(sdat$fixedBMean == 0L) 0 else as.numeric(sdat$BMeandat)[1],
    Bbeta = matrix(0, nrow = item_beta_rows(freeB), ncol = sdat$NBitemPreds),
    invspApars = rep(0, freeA),
    invspAMean = if(sdat$fixedAMean == 0L) 0 else as.numeric(sdat$invspAMeandat)[1],
    invspAbeta = matrix(0, nrow = A_beta_rows, ncol = sdat$NAitemPreds),
    logitCpars = rep(0, freeC),
    logitCMean = if(sdat$fixedCMean == 0L) 0 else as.numeric(sdat$logitCMeandat)[1],
    logitCbeta = matrix(0, nrow = item_beta_rows(freeC), ncol = sdat$NCitemPreds),
    logitDpars = rep(0, freeD),
    logitDMean = if(sdat$fixedDMean == 0L) 0 else as.numeric(sdat$logitDMeandat)[1],
    logitDbeta = matrix(0, nrow = item_beta_rows(freeD), ncol = sdat$NDitemPreds)
  )

  state
}

## A warm start: the initial state's parameters replaced by a previous fit's,
## matched by label -- items, dimensions, persons, predictors -- and taken
## through the previous fit's reported values, inverted through this model's
## own links (a loading may be signed in one model and softplus in the
## other). Whatever the previous fit lacks (a new DIF coefficient, a newly
## freed asymptote, a new dimension's correlations) keeps its default. When
## the previous fit had one dimension and this one has several, an item's
## loading and the persons' abilities carry over to each dimension, and the
## ability coefficients to every dimension. Mutates nothing; returns the
## state. `labels`: item, scale and id labels in sdat's internal order, and
## the person- and B-item-predictor names in sdat's column order.
bigIRT_laplace_warm_state <- function(state, sdat, prev, labels){
  pp <- prev$pars; ps <- prev$prepared
  if(is.null(pp) || is.null(ps)) stop("startFrom must be a fit from fitIRT().", call. = FALSE)
  K <- as.integer(sdat$Nscales); Kp <- as.integer(ps$Nscales)
  p_items <- rownames(pp$B); p_scales <- colnames(pp$A) %||% colnames(pp$Ability)
  jmap <- match(labels$items, p_items)
  smap <- if(Kp == 1L) rep(1L, K) else match(labels$scales, p_scales)
  Ap <- as.matrix(pp$A)
  ## Items: intercepts, loadings, asymptotes.
  for(j in which(!is.na(jmap))){
    jp <- jmap[j]
    if(sdat$freeBref[j] > 0L && is.finite(pp$B[jp])) state$Bpars[sdat$freeBref[j]] <- pp$B[jp]
    if(sdat$freeCref[j] > 0L && ps$fixedClogit[jp] == 0L && pp$C[jp] > 0 && pp$C[jp] < .5)
      state$logitCpars[sdat$freeCref[j]] <- cfunci(pp$C[jp])
    if(sdat$freeDref[j] > 0L && ps$fixedDlogit[jp] == 0L && pp$D[jp] > .5 && pp$D[jp] < 1)
      state$logitDpars[sdat$freeDref[j]] <- stats::qlogis(2 * pp$D[jp] - 1)
    for(si in seq_len(K)){
      r <- sdat$freeAref[(j - 1L) * K + si]
      if(r == 0L) next
      sp <- smap[si]
      ## A dimension the previous fit did not have: the item's only loading.
      if(is.na(sp)){ nz <- which(Ap[jp, ] != 0); if(length(nz) != 1L) next; sp <- nz }
      a <- Ap[jp, sp]
      if(!is.finite(a) || a == 0) next
      signed <- length(sdat$signedA) && as.integer(sdat$signedA[(j - 1L) * K + si]) == 1L
      if(signed) state$invspApars[r] <- a else if(a > 1e-8) state$invspApars[r] <- afunci(a)
    }
  }
  ## Item-specific DIF coefficients on B, by item and predictor name.
  if(length(state$Bbeta) && sdat$itemSpecificBetas == 1L && length(pp$Bbeta) && ps$itemSpecificBetas == 1L){
    pcol <- match(labels$Bpreds, colnames(pp$Bbeta))
    for(j in which(!is.na(jmap) & sdat$freeBref > 0L)){
      rp <- ps$freeBref[jmap[j]]
      if(rp == 0L) next
      ok <- !is.na(pcol)
      state$Bbeta[sdat$freeBref[j], ok] <- pp$Bbeta[rp, pcol[ok]]
    }
  }
  ## Ability coefficients, by dimension and predictor name.
  if(length(state$Abilitybeta) && length(pp$Abilitybeta)){
    pcol <- match(labels$personPreds, colnames(pp$Abilitybeta))
    for(si in seq_len(K)) if(!is.na(smap[si])){
      ok <- !is.na(pcol)
      state$Abilitybeta[si, ok] <- pp$Abilitybeta[smap[si], pcol[ok]]
    }
  }
  ## Hyperparameter means, when free in both.
  if(sdat$fixedBMean == 0L && length(pp$BMeanpar)) state$BMean <- pp$BMeanpar
  if(sdat$fixedAMean == 0L && length(pp$invspAMeanpar)) state$invspAMean <- pp$invspAMeanpar
  if(sdat$fixedCMean == 0L && length(pp$logitCMeanpar) && ps$fixedCMean == 0L) state$logitCMean <- pp$logitCMeanpar
  if(sdat$fixedDMean == 0L && length(pp$logitDMeanpar) && ps$fixedDMean == 0L) state$logitDMean <- pp$logitDMeanpar
  if(sdat$fixedAbilityMean == 0L && length(pp$AbilityMeanpar) == K) state$AbilityMean <- pp$AbilityMeanpar
  ## The correlations, when they are estimated (fixed ones stay as given) and
  ## the dimensions are the same.
  if(isTRUE(labels$estimate_corr) && K > 1L && Kp == K && !anyNA(smap) && !is.null(ps$AbilityCorr)){
    R <- as.matrix(ps$AbilityCorr)[smap, smap, drop = FALSE]
    state$AbilityCorr <- R
    state$AbilityCorrPars <- bigIRT_laplace_pack_corr(R, paramization = state$laplaceCorrParam)
  }
  ## The persons' modes, as the starting point of their own solves.
  pm <- prev$personPosterior$mode
  if(!is.null(pm)){
    imap <- match(labels$ids, rownames(pp$Ability))
    free <- sdat$fixedAbilityLogical == 0L
    for(si in seq_len(K)){
      sp <- smap[si]; if(is.na(sp)) sp <- 1L
      ok <- !is.na(imap) & free[, si]
      state$AbilityBase[ok, si] <- pm[imap[ok], sp]
    }
  }
  state
}

bigIRT_laplace_training_rows <- function(sdat){
  which(as.integer(sdat$trainingLogical) == 1L)
}

## Precompute row-level indexing and fixed pieces used repeatedly by the
## Laplace backend. Inputs: `sdat`, optional row subset. Returns immutable
## lookup structures for vectorized row-effective parameter construction.
bigIRT_laplace_row_context <- function(sdat, rows = bigIRT_laplace_training_rows(sdat)){
  rows <- as.integer(rows)
  nrows <- length(rows)
  K <- sdat$Nscales
  ## Plain vectors, not the prepared data's 1-d arrays: every native wrapper
  ## coerces with as.integer()/as.numeric(), which is free on a plain vector
  ## of the right mode but copies one that carries a dim. Kept as arrays,
  ## eleven response-length vectors were copied on every evaluation, in
  ## serial ahead of the parallel kernel -- 13 per cent of a 2-million-
  ## response 3PL fit at 16 threads.
  ids <- as.vector(sdat$id[rows])
  items <- as.vector(sdat$item[rows])
  item_offsets <- (items - 1L) * K

  ## The person predictors at these rows, taken once (a response-length
  ## matrix); which of them vary within person; and the constant ones by
  ## person.
  if(sdat$NpersonPreds > 0){
    ## (All rows: the stored matrix itself, not a copy; converting a shared
    ## object, even to the same mode, would duplicate it.)
    person_pred <- if(identical(rows, seq_len(nrow(sdat$personPreds)))) sdat$personPreds else
      sdat$personPreds[rows, , drop = FALSE]
    if(!is.matrix(person_pred) || !is.double(person_pred)) person_pred <- bigIRT_as_numeric_matrix(person_pred)
    first <- match(ids, ids)
    person_pred_varies <- bigIRT_laplace_person_pred_varies(person_pred, ids, first = first)
    const_cols <- which(!person_pred_varies)
    person_pred_person <- matrix(0, sdat$Nsubs, length(const_cols))
    ## (Constant within person, so each person's first response holds it.)
    f1 <- which(first == seq_along(first))
    if(length(const_cols)) person_pred_person[ids[f1], ] <- person_pred[f1, const_cols, drop = FALSE]
  } else {
    person_pred <- matrix(0, nrow = nrows, ncol = 0); person_pred_varies <- logical(0)
    person_pred_person <- matrix(0, sdat$Nsubs, 0)
  }

  fixed_ability <- matrix(FALSE, nrow = nrows, ncol = K)
  fixed_ability_value <- matrix(0, nrow = nrows, ncol = K)
  fixed_A <- matrix(FALSE, nrow = nrows, ncol = K)
  fixed_A_value <- matrix(0, nrow = nrows, ncol = K)
  A_ref <- matrix(0L, nrow = nrows, ncol = K)

  for(si in seq_len(K)){
    fixed_ability[, si] <- sdat$fixedAbilityLogical[ids, si] == 1L
    fixed_ability_value[, si] <- sdat$Abilitydata[ids, si]

    aidx <- item_offsets + si
    fixed_A[, si] <- sdat$fixedAlog[aidx] == 1L
    fixed_A_value[, si] <- sdat$Adata[aidx]
    ref <- sdat$freeAref[aidx]
    ref[fixed_A[, si]] <- 0L
    A_ref[, si] <- ref
  }

  B_ref <- as.vector(sdat$freeBref[items])
  B_ref[sdat$fixedB[items] == 1L] <- 0L
  C_ref <- as.vector(sdat$freeCref[items])
  C_ref[sdat$fixedClogit[items] == 1L] <- 0L
  D_ref <- as.vector(sdat$freeDref[items])
  D_ref[sdat$fixedDlogit[items] == 1L] <- 0L

  list(
    rows = rows,
    ids = ids,
    items = items,
    fixed_ability = fixed_ability,
    fixed_ability_value = fixed_ability_value,
    fixed_A = fixed_A,
    fixed_A_value = fixed_A_value,
    A_ref = A_ref,
    ## Per free loading, indexed by A_ref: 1 for the identity link.
    A_signed = bigIRT_laplace_signed_A(sdat),
    B_ref = B_ref,
    B_fixed = as.vector(sdat$fixedB[items] == 1L),
    B_fixed_value = as.numeric(sdat$Bdata[items]),
    C_ref = C_ref,
    C_fixed = as.vector(sdat$fixedClogit[items] == 1L),
    C_fixed_value = as.numeric(sdat$Cdata[items]),
    D_ref = D_ref,
    D_fixed = as.vector(sdat$fixedDlogit[items] == 1L),
    D_fixed_value = as.numeric(sdat$Ddata[items]),
    person_pred = person_pred,
    ## What the kernels are handed: the same, or with no person predictors a
    ## one-column zero matrix (some Eigen paths mishandle zero columns).
    ## Built here once; it was a response-length allocation per evaluation.
    person_pred_kernel = if(ncol(person_pred) == 0L) matrix(0, nrow = nrows, ncol = 1L) else person_pred,
    ## Constant for the life of the fit; see the note on the accessor.
    person_pred_varies = person_pred_varies,
    ## The predictors that are constant within person, one row per person:
    ## the ability-coefficient gradient needs them at that level, and built
    ## from the response rows on every evaluation they cost a
    ## response-length copy each time (bigIRT_laplace_ability_beta_contribution).
    person_pred_person = person_pred_person,
    ## The native ability-beta kernel wants these in a fixed storage mode. They
    ## do not change while the fit runs, and converting 8 million responses on
    ## every gradient evaluation was showing up in the profile.
    ids_int = as.integer(ids),
    score = as.numeric(sdat$score[rows]),
    fixed_ability_int = matrix(as.integer(fixed_ability), nrow = nrows, ncol = K),
    ## Rows grouped by person. The ability-beta gradient needs a person total
    ## before it can weight that person's responses, and with the rows grouped
    ## that dependency is local: both passes run over one person's handful of
    ## rows rather than over the whole response set twice. It also makes the
    ## sweep parallel, since persons are disjoint. Response data are often
    ## already in this order, but nothing guarantees it.
    person_row_order = as.integer(order(ids)) - 1L,
    person_row_start = as.integer(c(0L, cumsum(tabulate(ids, nbins = sdat$Nsubs)))),
    # Both predictor matrices are long-row matrices in standata.  Index them
    # with `rows`, never with the item id: item ids are not row positions.
    A_pred = if(sdat$NAitemPreds > 0) as.matrix(sdat$itemPreds[rows, sdat$AitemPreds, drop = FALSE]) else matrix(0, nrow = nrows, ncol = 0),
    B_pred = if(sdat$NBitemPreds > 0) as.matrix(sdat$itemPreds[rows, sdat$BitemPreds, drop = FALSE]) else matrix(0, nrow = nrows, ncol = 0),
    C_pred = if(sdat$NCitemPreds > 0) as.matrix(sdat$itemPreds[rows, sdat$CitemPreds, drop = FALSE]) else matrix(0, nrow = nrows, ncol = 0),
    D_pred = if(sdat$NDitemPreds > 0) as.matrix(sdat$itemPreds[rows, sdat$DitemPreds, drop = FALSE]) else matrix(0, nrow = nrows, ncol = 0)
  )
}

## Group means of the predictors. These were accumulated a row at a time in R,
## which is a loop over every response: 12 seconds of an 8.1M-response fit for
## a quantity rowsum produces in one call. As elsewhere in this file, rowsum
## returns groups in the order encountered rather than in level order, so the
## result is scattered back by label rather than assumed aligned.
bigIRT_laplace_group_means <- function(x, group, ngroups, ncols){
  if(ncols == 0) return(matrix(0, nrow = ngroups, ncol = 0))
  counts <- tabulate(group, nbins = ngroups)
  acc <- rowsum(x, group = group, reorder = FALSE)
  out <- matrix(0, nrow = ngroups, ncol = ncols)
  out[as.integer(rownames(acc)), ] <- acc
  out / pmax(counts, 1)
}

bigIRT_laplace_person_means_by_id <- function(sdat)
  bigIRT_laplace_group_means(sdat$personPreds, sdat$id, sdat$Nsubs, sdat$NpersonPreds)

bigIRT_laplace_item_means <- function(sdat)
  bigIRT_laplace_group_means(sdat$itemPreds, sdat$item, sdat$Nitems, sdat$NitemPreds)

bigIRT_laplace_row_effective <- function(state, sdat, thetaBase = state$AbilityBase,
  rows = seq_len(sdat$Nobs), include_raw = FALSE, context = NULL){
  context <- if(is.null(context)) bigIRT_laplace_row_context(sdat, rows = rows) else context
  rows <- context$rows
  nrows <- length(rows)
  K <- sdat$Nscales

  ability_offset <- if(sdat$NpersonPreds > 0 && length(state$Abilitybeta)) {
    context$person_pred %*% t(state$Abilitybeta)
  } else {
    matrix(0, nrow = nrows, ncol = K)
  }
  row_ability <- thetaBase[context$ids,, drop = FALSE] + ability_offset
  row_ability[context$fixed_ability] <- context$fixed_ability_value[context$fixed_ability]
  ability_offset[context$fixed_ability] <- 0

  loadings <- matrix(0, nrow = nrows, ncol = K)
  a_linear <- if(include_raw) matrix(NA_real_, nrow = nrows, ncol = K) else NULL
  signedA <- context$A_signed %||% bigIRT_laplace_signed_A(sdat)
  for(si in seq_len(K)){
    ref <- context$A_ref[, si]
    fixed <- context$fixed_A[, si]
    raw <- numeric(nrows)
    if(any(ref > 0L)) raw[ref > 0L] <- state$invspApars[ref[ref > 0L]]
    if(sdat$NAitemPreds > 0){
      beta_row <- bigIRT_beta_row(context$A_ref[, si], sdat, "A")
      keep <- beta_row > 0L
      if(any(keep)){
        raw[keep] <- raw[keep] + rowSums(context$A_pred[keep,, drop = FALSE] * state$invspAbeta[beta_row[keep],, drop = FALSE])
      }
    }
    loadings[, si] <- context$fixed_A_value[, si]
    if(any(!fixed)) loadings[!fixed, si] <- afunc(raw[!fixed])
    ## A signed loading (signedLoadings) is its raw value, not its softplus.
    if(any(signedA == 1L)){
      sg <- ref > 0L
      sg[sg] <- signedA[ref[sg]] == 1L
      if(any(sg)) loadings[sg, si] <- raw[sg]
    }
    if(include_raw) a_linear[, si] <- raw
  }

  b_row <- rep(0, nrows)
  b_row[context$B_fixed] <- context$B_fixed_value[context$B_fixed]
  keepB <- !context$B_fixed
  if(any(keepB)){
    b_row[keepB] <- as.numeric(state$Bpars)[as.integer(context$B_ref[keepB])]
    if(sdat$NBitemPreds > 0){
      brow <- bigIRT_beta_row(context$B_ref[keepB], sdat, "B")
      bpred <- context$B_pred[keepB,, drop = FALSE]
      beta_effect <- if(sdat$itemSpecificBetas == 0L) {
        as.numeric(bpred %*% as.numeric(state$Bbeta[1L,, drop = TRUE]))
      } else rowSums(bpred * state$Bbeta[brow, , drop = FALSE])
      b_row[keepB] <- b_row[keepB] + beta_effect
    }
    if(any(!is.finite(b_row[keepB])))
      stop("Non-finite effective difficulties in the Laplace item-predictor path.", call. = FALSE)
  }

  c_linear <- if(include_raw) numeric(nrows) else NULL
  c_row <- context$C_fixed_value
  keepC <- !context$C_fixed
  if(any(keepC)){
    rawC <- state$logitCpars[context$C_ref[keepC]]
    if(sdat$NCitemPreds > 0){
      crow <- bigIRT_beta_row(context$C_ref[keepC], sdat, "C")
      rawC <- rawC + rowSums(context$C_pred[keepC,, drop = FALSE] * state$logitCbeta[crow,, drop = FALSE])
    }
    c_row[keepC] <- cfunc(rawC)
    if(include_raw) c_linear[keepC] <- rawC
  }

  d_linear <- if(include_raw) numeric(nrows) else NULL
  d_row <- context$D_fixed_value
  keepD <- !context$D_fixed
  if(any(keepD)){
    rawD <- state$logitDpars[context$D_ref[keepD]]
    if(sdat$NDitemPreds > 0){
      drow <- bigIRT_beta_row(context$D_ref[keepD], sdat, "D")
      rawD <- rawD + rowSums(context$D_pred[keepD,, drop = FALSE] * state$logitDbeta[drow,, drop = FALSE])
    }
    d_row[keepD] <- dfunc(rawD)
    if(include_raw) d_linear[keepD] <- rawD
  }

  out <- list(
    rows = rows,
    loadings = loadings,
    ability_offset = ability_offset,
    row_ability = row_ability,
    b_row = b_row,
    c_row = c_row,
    d_row = d_row,
    eta_row = rowSums(loadings * row_ability) - b_row
  )
  if(include_raw){
    out$a_linear <- a_linear
    out$c_linear <- c_linear
    out$d_linear <- d_linear
  }
  out
}

## Approximate the direct Laplace gradient with respect to the packed
## correlation parameters while holding the resolved person summaries fixed.
## Inputs: current state, standata, direct-layout, and resolved posterior.
## Returns the gradient contribution for `layout$corr`; mutates nothing.
bigIRT_laplace_corr_grad <- function(state, sdat, layout, posterior, prior_precision_matrix, logdet_slope, jitter = 1e-8,
                                     adjoint_covariance = posterior$covariance){
  out <- numeric(length(layout$corr))
  if(length(layout$corr) == 0L) return(out)
  if(is.null(posterior$covariance)) stop("laplace_direct correlation gradients require posterior covariances.")
  if(missing(logdet_slope) || is.null(logdet_slope)) stop("laplace_direct correlation gradients require the log-determinant slope.")
  corr_paramization <- if(!is.null(state$laplaceCorrParam)) state$laplaceCorrParam else "normalized_chol"
  as.numeric(bigIRT_laplace_corr_grad_cpp_impl(
    theta_mode = posterior$theta_mode,
    covariance = posterior$covariance,
    covariance_adj = adjoint_covariance,
    precision = posterior$precision,
    prior_mean = state$AbilityMean,
    ability_sd = sdat$AbilitySD,
    corr_par = state$AbilityCorrPars,
    logdet_slope = logdet_slope,
    corr_paramization = bigIRT_laplace_corr_param_code(corr_paramization),
    jitter = jitter
  ))
}

bigIRT_laplace_item_prior <- function(state, sdat, layout = bigIRT_laplace_item_layout(sdat)){
  n_par <- bigIRT_laplace_layout_size(layout)
  if(!isTRUE(as.logical(sdat$dopriors))) return(list(value = 0, grad = numeric(n_par)))
  grad <- numeric(n_par)
  value <- 0

  signedA <- bigIRT_laplace_signed_A(sdat) == 1L
  for(b in names(bigIRT_item_blocks)){
    nm <- bigIRT_item_blocks[[b]]
    pars <- state[[nm[["pars"]]]]; mu <- state[[nm[["mean"]]]]; sd <- sdat[[nm[["sd"]]]]
    lay_b <- layout[[b]]; lay_m <- layout[[paste0(b, "_mean")]]
    if(length(pars)){
      ## A signed loading (signedLoadings) is centred at zero with the same
      ## SD, never at the estimated mean: invspAMean is the mean of the
      ## softplus pre-images of the positive loadings, a different scale and
      ## a different population, and only those pull on it.
      signed <- identical(b, "A") && any(signedA)
      centre <- if(signed) ifelse(signedA, 0, mu) else mu
      value <- value + sum(dnorm(pars, mean = centre, sd = sd, log = TRUE))
      if(length(lay_b)) grad[lay_b] <- grad[lay_b] - (pars - centre) / (sd^2)
      if(length(lay_m)) grad[lay_m] <- if(signed) sum(((pars - mu) / (sd^2))[!signedA]) else
        sum((pars - mu) / (sd^2))
    }
    if(length(lay_m)){
      hc <- as.numeric(sdat[[nm[["centre"]]]])[1]
      hsd <- pmax(as.numeric(sdat[[nm[["meansd"]]]])[1], 1e-8)
      value <- value + stats::dnorm(mu, mean = hc, sd = hsd, log = TRUE)
      grad[lay_m] <- grad[lay_m] - (mu - hc) / (hsd^2)
    }
  }

  betaScale <- as.numeric(sdat$betaScale)
  if(betaScale > 0){
    if(length(layout$ability_beta)){
      ## On the free coefficients: a shared one has one prior, not one per
      ## entry it stands for.
      ab <- bigIRT_beta_collapse(state$Abilitybeta, sdat, "mean")
      value <- value + sum(dnorm(ab, 0, betaScale, log = TRUE))
      grad[layout$ability_beta] <- grad[layout$ability_beta] - ab / (betaScale^2)
    }
    if(length(layout$A_beta)){
      value <- value + sum(dnorm(as.numeric(state$invspAbeta), 0, betaScale, log = TRUE))
      grad[layout$A_beta] <- grad[layout$A_beta] - as.numeric(state$invspAbeta) / (betaScale^2)
    }
    if(length(layout$B_beta)){
      value <- value + sum(dnorm(as.numeric(state$Bbeta), 0, betaScale, log = TRUE))
      grad[layout$B_beta] <- grad[layout$B_beta] - as.numeric(state$Bbeta) / (betaScale^2)
    }
    if(length(layout$C_beta)){
      value <- value + sum(dnorm(as.numeric(state$logitCbeta), 0, betaScale, log = TRUE))
      grad[layout$C_beta] <- grad[layout$C_beta] - as.numeric(state$logitCbeta) / (betaScale^2)
    }
    if(length(layout$D_beta)){
      value <- value + sum(dnorm(as.numeric(state$logitDbeta), 0, betaScale, log = TRUE))
      grad[layout$D_beta] <- grad[layout$D_beta] - as.numeric(state$logitDbeta) / (betaScale^2)
    }
  }

  list(value = value, grad = grad)
}

bigIRT_laplace_ability_mean_contribution <- function(state, sdat, posterior, prior_precision_matrix, layout, person_terms = NULL){
  out <- list(value = 0, grad = numeric(length(layout$ability_mean)))
  if(length(layout$ability_mean) == 0L) return(out)
  theta_mode <- as.matrix(posterior$theta_mode)
  mu <- as.numeric(state$AbilityMean)
  Q <- as.matrix(prior_precision_matrix)
  centered <- sweep(theta_mode, 2, mu, "-")
  out$grad <- colSums(centered %*% Q)
  ## Adjoint. The prior mean moves the solved mode, dtheta_i/dmu = H_i^-1 Q, and
  ## the log determinant is not part of the mode condition, so dL/dtheta_i is
  ## -g_i/2 rather than zero. This is the same term the ability regression
  ## coefficients need -- mu is the intercept those coefficients are measured
  ## against -- and leaving it out ran about two per cent short against finite
  ## differences.
  if(!is.null(person_terms) && !is.null(posterior$covariance)){
    Sig <- posterior$covariance
    K <- ncol(theta_mode)
    N <- nrow(theta_mode)
    gacc <- person_terms$slope
    QS <- array(0, c(K, K, N))
    for(k in seq_len(K)) for(l in seq_len(K)) for(m in seq_len(K))
      QS[k, l, ] <- QS[k, l, ] + Q[k, m] * Sig[m, l, ]
    adj <- numeric(K)
    for(k in seq_len(K)) for(l in seq_len(K))
      adj[k] <- adj[k] + sum(QS[k, l, ] * gacc[, l])
    out$grad <- out$grad - 0.5 * adj
  }
  if(isTRUE(as.logical(sdat$dopriors))){
    mu0 <- rep_len(as.numeric(sdat$AbilityMeandat), length(mu))
    mu_sd <- pmax(rep_len(as.numeric(sdat$AbilityMeanSD), length(mu)), 1e-8)
    out$value <- out$value + sum(stats::dnorm(mu, mean = mu0, sd = mu_sd, log = TRUE))
    out$grad <- out$grad - (mu - mu0) / (mu_sd^2)
  }
  out
}

bigIRT_laplace_person_step_block_cpp_impl <- function(id, score, theta_init,
  person_pred, fixed_ability, fixed_ability_value,
  A_ref, A_fixed_value, A_pred, A_signed,
  B_ref, B_fixed_value, B_pred,
  C_ref, C_fixed_value, C_pred,
  D_ref, D_fixed_value, D_pred,
  Abilitybeta, invspApars, invspAbeta, Bpars, Bbeta, logitCpars, logitCbeta, logitDpars, logitDbeta,
  prior_mean, prior_precision, free_mask,
  jitter, max_attempts, max_iter, tol, keep_covariance = FALSE, grain_size = 64L,
  person_row_order = integer(0), person_row_start = integer(0)){
  .Call(
    `_bigIRT_laplace_person_step_block_cpp_impl`,
    as.integer(id),
    as.integer(score),
    as.matrix(theta_init),
    as.matrix(person_pred),
    bigirt_int_matrix(fixed_ability, nrow(person_pred), ncol(theta_init)),
    as.matrix(fixed_ability_value),
    bigirt_int_matrix(A_ref, nrow(person_pred), ncol(theta_init)),
    as.matrix(A_fixed_value),
    as.matrix(A_pred),
    as.integer(A_signed),
    as.integer(B_ref),
    as.numeric(B_fixed_value),
    as.matrix(B_pred),
    as.integer(C_ref),
    as.numeric(C_fixed_value),
    as.matrix(C_pred),
    as.integer(D_ref),
    as.numeric(D_fixed_value),
    as.matrix(D_pred),
    as.matrix(Abilitybeta),
    as.numeric(invspApars),
    as.matrix(invspAbeta),
    as.numeric(Bpars),
    as.matrix(Bbeta),
    as.numeric(logitCpars),
    as.matrix(logitCbeta),
    as.numeric(logitDpars),
    as.matrix(logitDbeta),
    as.matrix(prior_mean),
    prior_precision,
    bigirt_int_matrix(free_mask, nrow(theta_init), ncol(theta_init)),
    as.numeric(jitter),
    as.integer(max_attempts),
    as.integer(max_iter),
    as.numeric(tol),
    as.logical(keep_covariance),
    as.integer(grain_size),
    ## The row context's person index (bigirt_obsindex.h), or empty to have
    ## the kernel build it.
    as.integer(person_row_order), as.integer(person_row_start)
  )
}

## Evaluate the fitted objective at `par`, solving every person mode inside the
## call. This is the Laplace objective, or its quadrature (`context$agq`) or
## second-order (`context$laplace2`) refinement; with `context$map` set it is
## the joint-MAP objective instead (R/mapBackend.R), which returns the same
## structure, so the optimiser, metric, certificate and information code work
## on either without knowing which.
## The evaluation context of the Laplace (and joint-MAP) objective: the
## parameter layout, the item and row context, the threading grain, and the
## latent-correlation parameterisation -- written into `state` as well, so the
## value and the gradient cannot decode the correlation differently. Every
## evaluation path builds its context here (it used to be assembled by hand
## in four places, which disagreed about the parameterisation's default).
## Returns list(context, state, layout).
bigIRT_laplace_context <- function(sdat, state, estimateAbilityCorr = FALSE,
                                   corr_paramization = state$laplaceCorrParam %||% "cpc",
                                   cores = 1L, map = FALSE, agq = NULL, laplace2 = FALSE,
                                   cache = FALSE){
  layout <- bigIRT_laplace_direct_layout(sdat, estimateAbilityCorr = isTRUE(estimateAbilityCorr))
  ilay <- layout[setdiff(names(layout), c("corr", "ability_mean", "ability_beta"))]
  ctx <- bigIRT_laplace_item_context(sdat, layout = ilay)
  ctx$grain_size <- bigIRT_laplace_subject_grain(sdat$Nsubs, cores)
  ctx$direct_layout <- layout
  ctx$estimateAbilityCorr <- isTRUE(estimateAbilityCorr)
  ctx$corr_paramization <- corr_paramization
  ctx$map <- isTRUE(map)
  ## Data, not parameters: taken once rather than subset on every evaluation.
  ctx$score_rows <- as.integer(sdat$score[ctx$train_rows])
  if(!is.null(agq)) ctx$agq <- agq
  if(isTRUE(laplace2)) ctx$laplace2 <- TRUE
  if(isTRUE(cache)) ctx$cache <- new.env(parent = emptyenv())
  state$laplaceCorrParam <- corr_paramization
  list(context = ctx, state = state, layout = layout)
}

bigIRT_laplace_direct_objective <- function(par, state, sdat, prior_precision,
  theta_init = state$AbilityBase, jitter = 1e-6, max_attempts = 8L,
  max_iter = 50L, tol = 1e-6, keep_covariance = FALSE, context = NULL){
  if(isTRUE(context$map))
    return(bigIRT_map_objective(par = par, state = state, sdat = sdat,
      prior_precision = prior_precision, theta_init = theta_init, jitter = jitter,
      max_attempts = max_attempts, max_iter = max_iter, tol = tol,
      keep_covariance = keep_covariance, context = context))
  wall_time_sec <- function() as.numeric(proc.time()[["elapsed"]])
  t_total0 <- wall_time_sec()
  estimateAbilityCorr <- isTRUE(context$estimateAbilityCorr)
  t_setup0 <- wall_time_sec()
  if(is.null(context)) stop("The Laplace objective needs a context: bigIRT_laplace_context().", call. = FALSE)
  curState <- bigIRT_laplace_unpack_direct_state(
    par, state, sdat,
    layout = context$direct_layout,
    corr_paramization = context$corr_paramization
  )
  row_context <- context$row_context
  ## Which free loadings take the identity link; every kernel below is told.
  A_signed <- row_context$A_signed %||% bigIRT_laplace_signed_A(sdat)

  # Some C++ kernels have brittle handling for 0-column Eigen matrices.
  # When there are no person predictors, replace 0-column predictor inputs
  # with 1-column all-zero matrices (math unchanged).
  person_pred <- row_context$person_pred_kernel %||% row_context$person_pred
  ability_beta <- curState$Abilitybeta
  if(ncol(row_context$person_pred) == 0L){
    if(ncol(person_pred) == 0L) person_pred <- matrix(0, nrow = nrow(person_pred), ncol = 1L)
    ability_beta <- matrix(0, nrow = nrow(ability_beta), ncol = 1L)
  }

  prior_mean <- matrix(rep(curState$AbilityMean, each = sdat$Nsubs), nrow = sdat$Nsubs)
  prior_mats <- if(isTRUE(context$estimateAbilityCorr)) {
    bigIRT_laplace_prior_mats(sdat, AbilityCorr = curState$AbilityCorr, jitter = jitter)
  } else {
    list(
      corr = as.matrix(sdat$AbilityCorr),
      precision = if(length(dim(prior_precision)) == 3L) prior_precision[,,1] else prior_precision,
      precision_array = prior_precision
    )
  }
  ## The data and parameter arguments every native kernel takes, built once
  ## per evaluation: each call below adds only what is particular to it, so
  ## the kernels cannot be handed different data or parameters.
  kargs <- list(
    id = row_context$ids, score = context$score_rows %||% sdat$score[context$train_rows],
    person_pred = person_pred,
    fixed_ability = row_context$fixed_ability_int %||% row_context$fixed_ability,
    fixed_ability_value = row_context$fixed_ability_value,
    A_ref = row_context$A_ref, A_fixed_value = row_context$fixed_A_value,
    A_pred = row_context$A_pred, A_signed = A_signed,
    B_ref = row_context$B_ref, B_fixed_value = row_context$B_fixed_value, B_pred = row_context$B_pred,
    C_ref = row_context$C_ref, C_fixed_value = row_context$C_fixed_value, C_pred = row_context$C_pred,
    D_ref = row_context$D_ref, D_fixed_value = row_context$D_fixed_value, D_pred = row_context$D_pred,
    Abilitybeta = ability_beta, invspApars = curState$invspApars, invspAbeta = curState$invspAbeta,
    Bpars = curState$Bpars, Bbeta = curState$Bbeta, logitCpars = curState$logitCpars,
    logitCbeta = curState$logitCbeta, logitDpars = curState$logitDpars, logitDbeta = curState$logitDbeta,
    prior_mean = prior_mean, prior_precision = prior_mats$precision_array,
    free_mask = 1L - sdat$fixedAbilityLogical,
    person_row_order = row_context$person_row_order %||% integer(0),
    person_row_start = row_context$person_row_start %||% integer(0))
  setup_sec <- wall_time_sec() - t_setup0
  t_kernel0 <- wall_time_sec()
  ## Whether the adjoint gradient path runs decides whether the kernel should
  ## hand back the per-response effective values it derives along the way.
  ## With `context$agq` set, the person integrals are done by adaptive
  ## Gauss-Hermite quadrature centred at the Laplace mode instead of by the
  ## Laplace approximation itself (R/agq.R, src/agq_backend.cpp). The mode
  ## solve is the same; what replaces the Laplace item kernel is a quadrature
  ## over each person's posterior, and every gradient block becomes a
  ## posterior expectation.
  agq_rule <- context$agq
  need_person_terms <- is.null(agq_rule) && (length(context$direct_layout$ability_beta) > 0L ||
    (isTRUE(context$estimateAbilityCorr) && length(context$direct_layout$corr) > 0L) ||
    length(context$direct_layout$ability_mean) > 0L)
  if(!is.null(agq_rule)) {
    t_p0 <- wall_time_sec()
    ## `context$agq_centre`, a posterior from an earlier evaluation, holds the
    ## nodes where they are. The quadrature objective is then an ordinary
    ## smooth function whose exact gradient is the Fisher-identity one, which
    ## is what the gradient tests use.
    posterior_q <- if(!is.null(context$agq_centre)) context$agq_centre else do.call(bigIRT_laplace_person_step_block_cpp_impl,
      c(kargs, list(theta_init = theta_init, jitter = jitter, max_attempts = max_attempts,
        max_iter = max_iter, tol = tol, keep_covariance = keep_covariance,
        grain_size = context$grain_size)))
    t_p1 <- wall_time_sec()
    aq <- do.call(bigIRT_agq_fg_cpp_impl, c(kargs, list(
      theta_mode = posterior_q$theta_mode, precision = posterior_q$precision,
      rule = agq_rule, want_person = isTRUE(context$agq_want_person),
      grain_size = context$grain_size,
      ## The certificate's item blocks (R/certify.R), when it asks.
      block_items = if(isTRUE(context$agq_blocks)) row_context$items else integer(0))))
    t_p2 <- wall_time_sec()
    direct_fg <- list(value = aq$value, posterior = posterior_q, item_fg = aq,
      timings = list(personKernelSec = t_p1 - t_p0, itemKernelSec = t_p2 - t_p1,
        kernelSec = t_p2 - t_p0))
  } else direct_fg <- do.call(bigIRT_laplace_direct_block_fg_cpp_impl, c(kargs, list(
    theta_init = theta_init, jitter = jitter, max_attempts = max_attempts,
    max_iter = max_iter, tol = tol, keep_covariance = keep_covariance,
    grain_size = context$grain_size, want_row_effective = need_person_terms)))
  kernel_sec <- wall_time_sec() - t_kernel0
  kernel_timings <- direct_fg$timings
  posterior <- direct_fg$posterior
  laplace_value <- direct_fg$value
  t_prior0 <- wall_time_sec()
  prior_norm_value <- if(isTRUE(context$estimateAbilityCorr)) {
    0.5 * sdat$Nsubs * as.numeric(determinant(prior_mats$precision, logarithm = TRUE)$modulus)
  } else 0
  prior <- bigIRT_laplace_item_prior(curState, sdat, layout = context$direct_layout)
  prior_sec <- wall_time_sec() - t_prior0
  t_grad0 <- wall_time_sec()
  approx_grad <- numeric(length(par))
  item_fg <- direct_fg$item_fg
  if(length(context$layout$A)){
    approx_grad[context$layout$A] <- approx_grad[context$layout$A] + as.numeric(item_fg$grad_A)
    if(sdat$NAitemPreds > 0 && length(context$layout$A_beta)) approx_grad[context$layout$A_beta] <- approx_grad[context$layout$A_beta] + as.numeric(item_fg$grad_A_beta)
  }
  if(length(context$layout$B)){
    approx_grad[context$layout$B] <- approx_grad[context$layout$B] + as.numeric(item_fg$grad_B)
    if(sdat$NBitemPreds > 0 && length(context$layout$B_beta)) approx_grad[context$layout$B_beta] <- approx_grad[context$layout$B_beta] + as.numeric(item_fg$grad_B_beta)
  }
  if(length(context$layout$C)){
    approx_grad[context$layout$C] <- approx_grad[context$layout$C] + as.numeric(item_fg$grad_C)
    if(sdat$NCitemPreds > 0 && length(context$layout$C_beta)) approx_grad[context$layout$C_beta] <- approx_grad[context$layout$C_beta] + as.numeric(item_fg$grad_C_beta)
  }
  if(length(context$layout$D)){
    approx_grad[context$layout$D] <- approx_grad[context$layout$D] + as.numeric(item_fg$grad_D)
    if(sdat$NDitemPreds > 0 && length(context$layout$D_beta)) approx_grad[context$layout$D_beta] <- approx_grad[context$layout$D_beta] + as.numeric(item_fg$grad_D_beta)
  }
  if(length(prior$grad)) approx_grad[seq_along(prior$grad)] <- approx_grad[seq_along(prior$grad)] + prior$grad
  item_grad_sec <- wall_time_sec() - t_grad0
  ## The ability-predictor and latent-correlation gradients both need the
  ## per-person score and log-determinant slope, so build the response rows and
  ## those sums once and share them.
  ## Where a person's data curvature was clipped (the same decision the item
  ## kernel takes for its own log-determinant terms), the log-determinant
  ## slopes use the clip's own derivative, Sigma_ld (posterior_ld), and the
  ## mode adjoints the inverse of the actual Hessian (posterior_adj); see
  ## bigirt_clip_inverses in src/laplace_backend.cpp. For everyone else both
  ## are the posterior covariance. The correlation gradient's -Sigma/2 is
  ## neither and keeps the real covariance. Using the covariance regardless
  ## missed central differences by up to 85 per cent on the beta gradient;
  ## zeroing the slope instead, as from early to late November 2026, by 55 per
  ## cent on the correlation gradient.
  posterior_ld <- posterior; posterior_adj <- posterior
  clip_idx <- as.integer(posterior$clip_index %||% integer(0))
  if(length(clip_idx) && !is.null(posterior$covariance)){
    posterior_ld$covariance[, , clip_idx] <- posterior$clip_ld
    posterior_adj$covariance[, , clip_idx] <- posterior$clip_adj
  }
  person_terms <- NULL
  row_effective <- NULL
  if(need_person_terms){
    ## The block kernel already derived these while evaluating the likelihood,
    ## so take them rather than rebuilding the same four quantities in R. That
    ## rebuild was a quarter of every objective evaluation on fits with person
    ## covariates, and keeping one implementation means the gradient and the
    ## objective cannot drift apart.
    row_effective <- direct_fg$item_fg$row_effective
    if(is.null(row_effective))
      row_effective <- bigIRT_laplace_row_effective(
        state = curState, sdat = sdat, thetaBase = posterior$theta_mode,
        rows = context$train_rows, context = row_context)
    ## When a person predictor varies within person the beta gradient needs a
    ## second sweep only if its D accumulator is refused; otherwise both come
    ## out of one.
    beta_vary <- if(length(context$direct_layout$ability_beta))
      which(bigIRT_laplace_person_pred_within_varying(row_context)) else integer(0)
    fused <- if(length(beta_vary))
      bigIRT_laplace_person_beta_fused(sdat = sdat, posterior = posterior_ld,
        adjoint_covariance = posterior_adj$covariance,
        row_effective = row_effective, row_context = row_context,
        vary_idx = beta_vary) else NULL
    person_terms <- if(!is.null(fused)) fused[c("score", "slope")] else
      bigIRT_laplace_person_row_terms(
        sdat = sdat, posterior = posterior_ld,
        row_effective = row_effective, row_context = row_context
      )
  }
  if(!is.null(agq_rule)){
    ## Quadrature: each person-side block is a posterior expectation the
    ## kernel has already summed. The ability mean and the covariate
    ## coefficients enter through the prior's quadratic form and each row's
    ## ability; the correlations through the prior alone.
    lay <- context$direct_layout
    if(length(lay$ability_beta))
      approx_grad[lay$ability_beta] <- approx_grad[lay$ability_beta] +
        bigIRT_beta_collapse(direct_fg$item_fg$grad_ability_beta, sdat, "sum")
    if(length(lay$ability_mean)){
      mu <- as.numeric(curState$AbilityMean)
      g_mu <- as.numeric(direct_fg$item_fg$grad_mean)
      if(isTRUE(as.logical(sdat$dopriors))){
        mu0 <- rep_len(as.numeric(sdat$AbilityMeandat), length(mu))
        mu_sd <- pmax(rep_len(as.numeric(sdat$AbilityMeanSD), length(mu)), 1e-8)
        prior$value <- prior$value + sum(stats::dnorm(mu, mean = mu0, sd = mu_sd, log = TRUE))
        g_mu <- g_mu - (mu - mu0) / (mu_sd^2)
      }
      approx_grad[lay$ability_mean] <- g_mu
    }
    if(isTRUE(context$estimateAbilityCorr) && length(lay$corr))
      approx_grad[lay$corr] <- approx_grad[lay$corr] + bigIRT_agq_corr_grad(
        curState$AbilityCorrPars, direct_fg$item_fg$S, sdat,
        paramization = context$corr_paramization, jitter = jitter)
  }
  if(is.null(agq_rule) && length(context$direct_layout$ability_beta)){
    ## Accumulate. The item prior above already wrote this slot's beta prior
    ## gradient, and assigning over it dropped that term; every item beta slot
    ## accumulates for the same reason. Against finite differences the missing
    ## piece scaled exactly as 1/betaScale^2 -- invisible at a loose prior,
    ## worth .08 per cent at betaScale 5 and 8 per cent at betaScale 1.
    approx_grad[context$direct_layout$ability_beta] <- approx_grad[context$direct_layout$ability_beta] + bigIRT_beta_collapse(
      bigIRT_laplace_ability_beta_contribution(
        state = curState,
        sdat = sdat,
        posterior = posterior_ld,
        row_context = row_context,
        layout = context$direct_layout,
        ## The prior precision AT THE CURRENT CORRELATION. This used to pass
        ## the function's `prior_precision` argument -- the precision at the
        ## correlation the fit started from -- so with correlations estimated
        ## the adjoint term Q Sigma g used a stale Q, and the gradient missed
        ## by 1.4 to 4 per cent at rho = 0.5 against central differences.
        ## Each of the two blocks had its own test and neither ran with the
        ## other (test-laplace-direct-gradients.R now does).
        prior_precision = prior_mats$precision_array,
        person_terms = person_terms,
        row_effective = row_effective,
        fused_beta = if(!is.null(fused)) fused$beta else NULL,
        adjoint_covariance = posterior_adj$covariance
      ), sdat, "sum")
  }
  ability_mean_sec <- 0
  if(is.null(agq_rule) && length(context$direct_layout$ability_mean)){
    t_mean0 <- wall_time_sec()
    ability_mean_contrib <- bigIRT_laplace_ability_mean_contribution(
      state = curState,
      sdat = sdat,
      posterior = posterior_adj,
      prior_precision_matrix = prior_mats$precision,
      layout = context$direct_layout,
      person_terms = person_terms
    )
    approx_grad[context$direct_layout$ability_mean] <- ability_mean_contrib$grad
    prior$value <- prior$value + ability_mean_contrib$value
    ability_mean_sec <- wall_time_sec() - t_mean0
  }
  corr_grad_sec <- 0
  if(is.null(agq_rule) && isTRUE(context$estimateAbilityCorr) && length(context$direct_layout$corr)){
    t_corr0 <- wall_time_sec()
    approx_grad[context$direct_layout$corr] <- approx_grad[context$direct_layout$corr] + bigIRT_laplace_corr_grad(
      state = curState,
      sdat = sdat,
      layout = context$direct_layout,
      posterior = posterior,
      adjoint_covariance = posterior_adj$covariance,
      prior_precision_matrix = prior_mats$precision,
      logdet_slope = person_terms$slope,
      jitter = jitter
    )
    corr_grad_sec <- wall_time_sec() - t_corr0
  }
  ## Second-order Laplace (context$laplace2): add each person's leading
  ## correction to the Laplace value, with its exact gradient; see
  ## src/laplace2_backend.cpp. Everything above is the Laplace objective.
  laplace2_value <- 0; laplace2_skipped <- NA_integer_
  if(isTRUE(context$laplace2) && is.null(agq_rule)){
    l2 <- do.call(bigIRT_laplace2_fg_cpp_impl, c(kargs, list(
      theta_mode = posterior$theta_mode, grain_size = context$grain_size,
      floor = context$laplace2_floor %||% 0)))
    laplace2_value <- l2$value; laplace2_skipped <- l2$skipped
    lay <- context$direct_layout
    add_blk <- function(idx, g) if(length(idx)) approx_grad[idx] <<- approx_grad[idx] + as.numeric(g)[seq_along(idx)]
    add_blk(lay$A, l2$grad_A); add_blk(lay$B, l2$grad_B); add_blk(lay$C, l2$grad_C); add_blk(lay$D, l2$grad_D)
    if(sdat$NAitemPreds > 0) add_blk(lay$A_beta, l2$grad_A_beta)
    if(sdat$NBitemPreds > 0) add_blk(lay$B_beta, l2$grad_B_beta)
    if(sdat$NCitemPreds > 0) add_blk(lay$C_beta, l2$grad_C_beta)
    if(sdat$NDitemPreds > 0) add_blk(lay$D_beta, l2$grad_D_beta)
    add_blk(lay$ability_beta, bigIRT_beta_collapse(l2$grad_ability_beta, sdat, "sum"))
    add_blk(lay$ability_mean, l2$grad_mean)
    if(isTRUE(context$estimateAbilityCorr) && length(lay$corr))
      add_blk(lay$corr, bigIRT_laplace2_corr_grad(curState$AbilityCorrPars, l2$grad_P0, sdat,
        paramization = context$corr_paramization, jitter = jitter))
  }
  ## Chain rule for the rescaled coordinates. The optimiser works in
  ## u = theta / par_scale, so dL/du = par_scale * dL/dtheta. Applied once, and
  ## here, so every contributor above -- kernel, adjoint, prior -- stays in the
  ## natural parameter scale.
  par_scale <- attr(context$direct_layout, "par_scale")
  if(length(par_scale) == length(approx_grad))
    approx_grad <- approx_grad * par_scale
  total_sec <- wall_time_sec() - t_total0
  list(
    value = laplace_value + prior_norm_value + prior$value + laplace2_value,
    laplace2_skipped = laplace2_skipped,
    approx_grad = approx_grad,
    state = curState,
    prior_mats = prior_mats,
    posterior = posterior,
    prior = prior,
    rowEffective = NULL,
    item_fg = item_fg,
    timings = list(
      totalSec = total_sec,
      setupSec = setup_sec,
      kernelSec = if(!is.null(kernel_timings$kernelSec)) kernel_timings$kernelSec else kernel_sec,
      personKernelSec = if(!is.null(kernel_timings$personKernelSec)) kernel_timings$personKernelSec else NA_real_,
      rowAssemblySec = if(!is.null(kernel_timings$rowAssemblySec)) kernel_timings$rowAssemblySec else NA_real_,
      itemKernelSec = if(!is.null(kernel_timings$itemKernelSec)) kernel_timings$itemKernelSec else NA_real_,
      priorSec = prior_sec,
      itemGradSec = item_grad_sec,
      abilityMeanSec = ability_mean_sec,
      corrGradSec = corr_grad_sec,
      postKernelSec = if(!is.null(kernel_timings$postKernelSec)) kernel_timings$postKernelSec else (total_sec - kernel_sec)
    )
  )
}

## One block-Newton direction over the item parameters, from an evaluation that
## retained the person posterior covariances. Returns a full-length step vector
## with zeros outside the item blocks; NULL when no blocks are available.
bigIRT_laplace_newton_step <- function(ev, sdat, context, layout){
  if(is.null(ev$posterior$covariance)) return(NULL)
  ## The evaluation already carries the response rows when person terms were
  ## wanted, and this runs once per polish step, so rebuilding them here was
  ## eight extra sweeps over the response set per fit.
  re <- ev$item_fg$row_effective
  if(is.null(re))
    re <- bigIRT_laplace_row_effective(
      state = ev$state, sdat = sdat, thetaBase = ev$posterior$theta_mode,
      rows = context$train_rows, context = context$row_context)
  bl <- bigIRT_item_info_blocks(state = ev$state, sdat = sdat, context = context,
    row_effective = re, posterior = ev$posterior,
    thetaBase = ev$posterior$theta_mode)
  if(is.null(bl)) return(NULL)
  P <- bl$P; ni <- bl$ni
  ps <- attr(layout, "par_scale")
  step <- numeric(length(ev$approx_grad))
  ## Each item steps over the parameters it has free, through its free
  ## position (bigIRT_item_free_pos): index j is item j only while no item
  ## has the parameter fixed, and with one difficulty anchored the free ones
  ## used to take no step at all.
  for(j in seq_len(ni)){
    f <- !is.na(bl$free_pos[, j])
    if(!any(f)) next
    idx <- bigIRT_item_coords(bl$free_pos, layout, j)[f]
    if(anyNA(idx) || any(idx < 1L)) next
    H <- matrix(bl$info[, , j], P, P)[f, f, drop = FALSE] + diag(bl$prior_precision[f, j], sum(f))
    ## The gradient arrives in the optimiser scale, and the curvature is in the
    ## natural one, so bring the curvature across before solving.
    if(length(ps) == length(step)){
      s <- ps[idx]
      H <- H * outer(s, s)
    }
    sol <- try(solve(H, ev$approx_grad[idx]), silent = TRUE)
    if(inherits(sol, "try-error") || any(!is.finite(sol))) next
    step[idx] <- sol
  }

  ## The mean hyperparameters too. Nothing else polishes them, and after the
  ## item blocks are cleaned up they are what is left: on an empirical-Bayes
  ## fit they held 41 per cent of the remaining gradient and kept it just the
  ## wrong side of the tolerance. Each enters only through the item prior, so
  ## its curvature is exact and needs no data pass:
  ##   d2/dmu2  =  Nitems / sd^2  +  1 / muSD^2.
  mean_blocks <- lapply(bigIRT_item_blocks, function(b) c(sd = b[["sd"]], musd = b[["meansd"]]))
  names(mean_blocks) <- paste0(names(mean_blocks), "_mean")
  ## Signed loadings are centred at zero, not at the A mean, so only the
  ## softplus ones count towards its curvature.
  n_free <- c(B_mean = length(ev$state$Bpars),
              A_mean = length(ev$state$invspApars) - sum(bigIRT_laplace_signed_A(sdat) == 1L),
              C_mean = length(ev$state$logitCpars), D_mean = length(ev$state$logitDpars))
  for(nm in names(mean_blocks)){
    idx <- layout[[nm]]
    if(!length(idx) || n_free[[nm]] == 0L) next
    sd_b <- suppressWarnings(as.numeric(sdat[[mean_blocks[[nm]][["sd"]]]])[1])
    mu_sd <- suppressWarnings(as.numeric(sdat[[mean_blocks[[nm]][["musd"]]]])[1])
    if(!isTRUE(is.finite(sd_b)) || sd_b <= 0) next
    H <- n_free[[nm]] / sd_b^2
    if(isTRUE(is.finite(mu_sd)) && mu_sd > 0) H <- H + 1 / mu_sd^2
    if(length(ps) == length(step)) H <- H * ps[idx]^2
    if(!is.finite(H) || H <= 0) next
    step[idx] <- ev$approx_grad[idx] / H
  }

  if(all(step == 0)) return(NULL)
  step
}

bigIRT_laplace_transformed_betas <- function(state, sdat){
  out <- list(
    Abilitybeta = state$Abilitybeta,
    Bbeta = state$Bbeta,
    Abeta = state$invspAbeta,
    Cbeta = state$logitCbeta,
    Dbeta = state$logitDbeta
  )

  if(length(state$invspAbeta)){
    ## d loading / d raw: logistic(raw) under softplus, 1 for a signed loading.
    a_slope <- inv_logit(state$invspApars)
    signedA <- bigIRT_laplace_signed_A(sdat) == 1L
    if(length(signedA) == length(a_slope) && any(signedA)) a_slope[signedA] <- 1
    if(nrow(state$invspAbeta) == 1L){
      a_mult <- mean(a_slope, na.rm = TRUE)
      if(!is.finite(a_mult)) a_mult <- 0
      out$Abeta <- state$invspAbeta * a_mult
    } else {
      out$Abeta <- state$invspAbeta * matrix(
        a_slope,
        nrow = nrow(state$invspAbeta),
        ncol = ncol(state$invspAbeta)
      )
    }
  }

  if(length(state$logitCbeta)){
    c_mult_vec <- 0.5 * inv_logit(state$logitCpars) * (1 - inv_logit(state$logitCpars))
    if(nrow(state$logitCbeta) == 1L){
      c_mult <- mean(c_mult_vec, na.rm = TRUE)
      if(!is.finite(c_mult)) c_mult <- 0
      out$Cbeta <- state$logitCbeta * c_mult
    } else {
      out$Cbeta <- state$logitCbeta * matrix(c_mult_vec, nrow = nrow(state$logitCbeta), ncol = ncol(state$logitCbeta))
    }
  }

  if(length(state$logitDbeta)){
    d_sig <- inv_logit(state$logitDpars)
    d_mult_vec <- 0.5 * d_sig * (1 - d_sig)
    if(nrow(state$logitDbeta) == 1L){
      d_mult <- mean(d_mult_vec, na.rm = TRUE)
      if(!is.finite(d_mult)) d_mult <- 0
      out$Dbeta <- state$logitDbeta * d_mult
    } else {
      out$Dbeta <- state$logitDbeta * matrix(d_mult_vec, nrow = nrow(state$logitDbeta), ncol = ncol(state$logitDbeta))
    }
  }

  out
}

## Per-person score and log-determinant slope, summed over a person's responses.
##
##   score_i = dl/dtheta_i
##   slope_i = dlog|H_i|/dtheta_i
##
## Both the ability-predictor and the latent-correlation gradients need the
## slope, and it is the same quantity, so it is built once per objective
## evaluation and shared. Vectorised over responses on purpose: the obvious
## per-response loop cost more than the rest of the fit put together.
bigIRT_laplace_person_row_terms_cpp_impl <- function(ids, y, eta, c_row, d_row,
  loadings, sigma, N, K){
  .Call(`_bigIRT_laplace_person_row_terms_cpp_impl`, as.integer(ids),
    bigirt_dbl(y), bigirt_dbl(eta), bigirt_dbl(c_row), bigirt_dbl(d_row),
    as.matrix(loadings), bigirt_dbl(sigma), as.integer(N), as.integer(K))
}

## Per-person score and log-determinant-slope terms.
##
## This was a third of every objective evaluation on fits with person
## covariates -- the adjoint gradient path needs it, and in R it walked
## Nobs-length vectors a dozen times over. The arithmetic is elementwise plus
## one scatter by person, so it moved to C++ whole. `impl = "R"` keeps the
## original available, and the two are checked against each other in the tests.
bigIRT_laplace_person_row_terms <- function(sdat, posterior, row_effective,
  row_context, impl = c("cpp", "R")){
  impl <- match.arg(impl)
  if(identical(impl, "R"))
    return(bigIRT_laplace_person_row_terms_R(sdat, posterior, row_effective, row_context))
  if(is.null(posterior$covariance))
    stop("bigIRT_laplace_person_row_terms needs posterior covariances; the caller must set keep_covariance.")
  K <- as.integer(sdat$Nscales)
  lo <- row_effective$loadings
  if(is.null(dim(lo))) lo <- matrix(lo, ncol = K)
  bigIRT_laplace_person_row_terms_cpp_impl(
    ids = row_context$ids,
    ## (The context's own double copy: subsetting and converting the scores
    ## here was a response-length copy on every evaluation.)
    y = row_context$score %||% sdat$score[row_context$rows],
    eta = row_effective$eta_row,
    c_row = row_effective$c_row,
    d_row = row_effective$d_row,
    loadings = lo,
    sigma = posterior$covariance,
    N = as.integer(sdat$Nsubs),
    K = K)
}

## Per-response pieces of the ability gradient and of the log-determinant
## slope. Both the person-level accumulation below and the ability-beta
## gradient need them, and a covariate that varies within person has to weight
## them BEFORE they are summed over responses, so they are built once here
## rather than derived twice.
bigIRT_laplace_row_gradient_pieces <- function(sdat, posterior, row_effective, row_context){
  K <- as.integer(sdat$Nscales)
  ids <- as.integer(row_context$ids)
  lo <- row_effective$loadings
  if(is.null(dim(lo))) lo <- matrix(lo, ncol = K)
  y <- row_context$score %||% as.numeric(sdat$score[row_context$rows])

  eta <- as.numeric(row_effective$eta_row)
  c_row <- as.numeric(row_effective$c_row)
  d_row <- as.numeric(row_effective$d_row)
  gg <- inv_logit(eta)
  qq <- gg * (1 - gg)
  u <- d_row - c_row
  p <- pmin(pmax(c_row + u * gg, 1e-12), 1 - 1e-12)
  s <- u * qq
  r <- pmax(p * (1 - p), 1e-12)
  co <- (y - p) / r
  grad_eta <- co * s
  dq_deta <- qq * (1 - 2 * gg)
  ds_deta <- u * dq_deta
  dr_deta <- s * (1 - 2 * p)

  ## The observed curvature and its eta derivative, mirroring
  ## bigirt_row_terms() in src/laplace_backend.cpp. This used to be Fisher
  ## information, s^2/r, and its derivative; it has to track the C++ or the
  ## parity test in test-inference.R fails, which is how the mismatch after
  ## the curvature change was caught.
  d2q_deta <- dq_deta * (1 - 2 * gg) - 2 * qq^2
  d2s_deta <- u * d2q_deta
  d2r_deta <- ds_deta * (1 - 2 * p) - 2 * s^2
  e <- y - p
  Nn <- -s * r - e * dr_deta
  dco <- Nn / r^2
  dNn <- -ds_deta * r - e * d2r_deta
  d2co <- (dNn * r - 2 * Nn * dr_deta) / r^3
  w_obs <- -(dco * s + co * ds_deta)
  dw_deta <- -(d2co * s + 2 * dco * ds_deta + co * d2s_deta)

  ## aSa = a' Sigma a per response, assembled from the K^2 posterior blocks.
  Sig <- posterior$covariance
  aSa <- numeric(length(ids))
  for(k in seq_len(K)) for(l in seq_len(K))
    aSa <- aSa + lo[, k] * lo[, l] * Sig[k, l, ids]

  ## hess_w is the weight each response puts into the person precision,
  ## H_i = sum_j hess_w_ij lo_ij lo_ij' + Q. The within-person beta gradient
  ## needs it separately; the person-level accumulation does not. It is the
  ## observed curvature, matching the C++; Fisher information s^2/r is only
  ## used for the Newton step, which this path is not part of.
  list(grad_eta = grad_eta, slope_w = dw_deta * aSa, hess_w = w_obs,
       loadings = lo, ids = ids)
}

bigIRT_laplace_person_row_terms_R <- function(sdat, posterior, row_effective, row_context){
  if(is.null(posterior$covariance)) stop("bigIRT_laplace_person_row_terms needs posterior covariances; the caller must set keep_covariance.")
  K <- as.integer(sdat$Nscales)
  N <- as.integer(sdat$Nsubs)
  pieces <- bigIRT_laplace_row_gradient_pieces(sdat, posterior, row_effective, row_context)
  ids <- pieces$ids
  lo <- pieces$loadings
  grad_eta <- pieces$grad_eta

  ## rowsum(reorder = FALSE) returns groups in the order they are encountered,
  ## not in level order, so the result has to be scattered back by label rather
  ## than assumed aligned. Response data are usually ordered by person, which
  ## makes the two coincide here and hid the difference; they do not coincide
  ## when the grouping is by item.
  acc_raw <- rowsum(cbind(grad_eta * lo, pieces$slope_w * lo), group = ids)
  acc <- matrix(0, N, 2L * K)
  acc[as.integer(rownames(acc_raw)), ] <- acc_raw
  list(score = acc[, seq_len(K), drop = FALSE],
       slope = acc[, K + seq_len(K), drop = FALSE])
}

## Gradient of the direct Laplace objective with respect to the ability
## regression coefficients.
##
## Ability enters as theta_i = base_i + beta x_i, with the prior on base_i, so
## beta moves the likelihood and the log determinant directly and moves the
## solved mode with them. Writing s_i for the score, H_i for the person
## precision, Q for the prior precision and g_i = dlog|H_i|/dtheta, the mode
## condition s_i - Q base_i = 0 makes dL/dbase_i equal -g_i/2 rather than zero,
## because the log determinant is not part of that condition. Differentiating
## the mode condition gives dbase_i/dbeta_km = x_im H_i^-1 J e_k with
## J = Q - H_i, and the J terms cancel down to
##
##   dL/dbeta = sum_i [ s_i - (1/2) Q H_i^-1 g_i ] x_i'
##
## An earlier version accumulated s_i - g_i/2, dropping the Q H_i^-1 that maps
## the log-determinant slope through the posterior. That factor varies from
## person to person, which is why its error against finite differences moved
## around instead of being a constant. H_i^-1 is the stored posterior
## covariance, which is why this needs keep_covariance.
## Which person predictors vary within a person? A covariate that is constant
## within person can be folded out of the sum over that person's responses; one
## that varies cannot, and the two need different gradients.
bigIRT_laplace_person_pred_within_varying <- function(row_context, tol = 1e-10){
  ## Computed once when the row context is built and carried on it: the
  ## predictors are data and cannot change during a fit, and rederiving this
  ## from every response on every gradient evaluation cost about a sixth of
  ## each one.
  if(!is.null(row_context$person_pred_varies)) return(row_context$person_pred_varies)
  bigIRT_laplace_person_pred_varies(row_context$person_pred, row_context$ids, tol)
}

bigIRT_laplace_person_pred_varies <- function(X, ids, tol = 1e-10, first = match(ids, ids)){
  if(is.null(X) || !NCOL(X)) return(logical(0))
  ## Column by column, against each person's first response: on the whole
  ## matrix, against person means, this held three response-length copies of
  ## every predictor at once (on Mindsteps, 27 columns of 18 million
  ## responses), and a per-person sum per column besides.
  vapply(seq_len(NCOL(X)), function(j){
    x <- if(is.matrix(X)) X[, j] else X[[j]]
    max(abs(x - x[first])) > tol
  }, logical(1))
}

## `adjoint_covariance` is the mode adjoint's covariance, which differs from
## posterior$covariance (the log-determinant's) only for a clipped person.
bigIRT_laplace_ability_beta_contribution <- function(state, sdat, posterior, row_context, layout, prior_precision, person_terms, row_effective = NULL, impl = c("cpp", "R"),
                                                   fused_beta = NULL, adjoint_covariance = NULL){
  out <- matrix(0, nrow = sdat$Nscales, ncol = sdat$NpersonPreds)
  if(length(layout$ability_beta) == 0L || sdat$NpersonPreds == 0L) return(out)
  if(is.null(posterior$covariance)) stop("laplace_direct Abilitybeta gradients require posterior covariances.")
  if(missing(prior_precision) || is.null(prior_precision)) stop("laplace_direct Abilitybeta gradients require the prior precision.")

  K <- as.integer(sdat$Nscales)
  N <- as.integer(sdat$Nsubs)
  P <- as.integer(sdat$NpersonPreds)
  ids <- as.integer(row_context$ids)
  ## The mode adjoint's covariance, for the Q Sigma g term below.
  Sig <- adjoint_covariance %||% posterior$covariance
  sacc <- person_terms$score
  gacc <- person_terms$slope

  fixedmask <- matrix(FALSE, N, K)
  fixedmask[ids, ] <- as.logical(row_context$fixed_ability)

  ## contrib_i = s_i - (1/2) Q_i Sigma_i g_i, built blockwise across persons.
  prior_is_array <- length(dim(prior_precision)) == 3L
  QS <- array(0, c(K, K, N))
  for(k in seq_len(K)) for(l in seq_len(K)) for(m in seq_len(K)){
    qkm <- if(prior_is_array) prior_precision[k, m, ] else prior_precision[k, m]
    QS[k, l, ] <- QS[k, l, ] + qkm * Sig[m, l, ]
  }

  reduce <- function(sx, gx){
    contrib <- sx
    for(k in seq_len(K)) for(l in seq_len(K))
      contrib[, k] <- contrib[, k] - 0.5 * QS[k, l, ] * gx[, l]
    contrib[fixedmask] <- 0
    contrib
  }

  varying <- bigIRT_laplace_person_pred_within_varying(row_context)

  ## Ability enters response j of person i as theta_i + x_ij' beta, so the
  ## derivative with respect to beta_p weights each RESPONSE by x_ijp. When x is
  ## constant within person that weight factors out of the sum over responses
  ## and the person-level totals can simply be multiplied by it. When it varies
  ## within person it cannot: summing first and weighting afterwards multiplies
  ## a person's whole score by one arbitrary response's covariate value, which
  ## is not the derivative of anything. Recovery of a known within-person effect
  ## was the symptom -- a true 0.50 came back as -0.31, sign and all -- while
  ## between-person effects, where the two agree, recovered correctly.
  out <- matrix(0, K, P)

  ## Person-constant covariates keep the cheap route: their weight factors out
  ## of the sum over a person's responses, so the person-level totals need only
  ## be multiplied by it. Mixed sets are common -- a within-person time term
  ## beside between-person ones -- and only the varying columns should pay for
  ## the exact path.
  const_idx <- which(!varying)
  if(length(const_idx)){
    ## (Built once with the row context; a context made elsewhere without it
    ## falls back to building it here.)
    xmat <- row_context$person_pred_person
    if(is.null(xmat) || ncol(xmat) != length(const_idx)){
      xmat <- matrix(0, N, length(const_idx))
      for(j in seq_along(const_idx)) xmat[ids, j] <- row_context$person_pred[, const_idx[j]]
    }
    out[, const_idx] <- t(reduce(sacc, gacc)) %*% xmat
  }

  vary_idx <- which(varying)
  if(length(vary_idx)){
    if(is.null(row_effective))
      stop("laplace_direct Abilitybeta gradients need the response rows when a person predictor varies within person.")
    ## The reduce() above is not the general gradient. It is the general
    ## gradient AFTER a cancellation that needs x outside the sum over a
    ## person's responses. With b_i the person's base ability, the mode shifts
    ## under beta as
    ##
    ##   db_i/dbeta_kp = -H_i^-1 sum_j hess_w_ij lo_ijk x_ijp lo_ij
    ##
    ## and for x constant within person that is -(I - H_i^-1 Q) x_ip, which
    ## makes the explicit and mode-driven halves of dlog|H_i|/dbeta cancel down
    ## to the single -1/2 Q Sigma g term. When x varies within person they do
    ## not cancel, and weighting the collapsed form by x --- which is what an
    ## earlier version of this function did --- weights an expression whose
    ## surviving terms have already been discarded. Central differences on the
    ## objective put that at a relative error of order one, sign included, while
    ## the between-person columns of the same fit matched to 7e-06.
    ##
    ## Written out and kept row-level, the three terms are
    ##
    ##   T1 = sum_j g_ij lo_ijk x_ijp
    ##   T2 = -1/2 sum_j slope_w_ij lo_ijk x_ijp
    ##   T3 = +1/2 sum_j hess_w_ij q_ij lo_ijk x_ijp,  q_ij = c_i' Sigma_i lo_ij
    ##
    ## with c_i = sum_j slope_w_ij lo_ij, which is exactly the per-person slope
    ## the caller has already accumulated. Every term is then a sum over
    ## responses of something times x_ijp, so the whole gradient is one
    ## crossprod and needs no per-covariate aggregation: it does not grow with
    ## the number of covariates, and there is no scattered write.
    out[, vary_idx] <- if(!is.null(fused_beta)) fused_beta else
      bigIRT_laplace_ability_beta_rows(
        sdat = sdat, posterior = posterior, row_effective = row_effective,
        row_context = row_context, gacc = gacc, vary_idx = vary_idx,
        impl = impl, adjoint_covariance = adjoint_covariance %||% posterior$covariance)
  }

  dimnames(out) <- NULL
  out
}

## One pass over the responses for the within-person ability-beta gradient.
## The C++ path repeats about twenty flops per row rather than materialising
## three vectors the length of the response set; the R path is kept as the
## reference the two are checked against.
bigIRT_laplace_ability_beta_rows <- function(sdat, posterior, row_effective,
                                             row_context, gacc, vary_idx,
                                             impl = c("cpp", "R"),
                                             adjoint_covariance = posterior$covariance){
  impl <- match.arg(impl)
  K <- as.integer(sdat$Nscales)
  N <- as.integer(sdat$Nsubs)
  ids <- row_context$ids_int
  if(is.null(ids)) ids <- as.integer(row_context$ids)
  X <- as.matrix(row_context$person_pred)
  lo <- row_effective$loadings
  if(is.null(dim(lo))) lo <- matrix(lo, ncol = K)

  if(identical(impl, "cpp")){
    fixed <- row_context$fixed_ability_int
    if(is.null(fixed))
      fixed <- matrix(as.integer(row_context$fixed_ability), nrow = length(ids), ncol = K)
    y <- row_context$score
    if(is.null(y)) y <- as.numeric(sdat$score[row_context$rows])
    return(bigIRT_laplace_ability_beta_rows_cpp_impl(
      ids = ids, y = y,
      eta = row_effective$eta_row, c_row = row_effective$c_row,
      d_row = row_effective$d_row,
      loadings = lo, sigma = posterior$covariance, sigma_adj = adjoint_covariance,
      cg = gacc, x = X, vary_idx = as.integer(vary_idx - 1L),
      fixed = fixed, N = N, K = K))
  }

  pieces <- bigIRT_laplace_row_gradient_pieces(sdat, posterior, row_effective, row_context)
  Sig <- adjoint_covariance
  q <- numeric(length(ids))
  for(m in seq_len(K)) for(n in seq_len(K))
    q <- q + gacc[ids, m] * Sig[m, n, ids] * lo[, n]
  W <- (pieces$grad_eta - 0.5 * pieces$slope_w + 0.5 * pieces$hess_w * q) * lo
  W[matrix(as.logical(row_context$fixed_ability), nrow = length(ids), ncol = K)] <- 0
  crossprod(W, X[, vary_idx, drop = FALSE])
}

bigIRT_laplace_ability_beta_rows_cpp_impl <- function(ids, y, eta, c_row, d_row,
    loadings, sigma, cg, x, vary_idx, fixed, N, K, sigma_adj = sigma){
  .Call(`_bigIRT_laplace_ability_beta_rows_cpp_impl`, as.integer(ids),
    as.numeric(y), as.numeric(eta), as.numeric(c_row), as.numeric(d_row),
    loadings, bigirt_dbl(sigma), bigirt_dbl(sigma_adj), cg, x, as.integer(vary_idx), fixed,
    as.integer(N), as.integer(K))
}

## Person row terms and the within-person ability-beta gradient from a single
## sweep over the responses, grouped by person. Returns NULL when there is
## nothing within-varying to fuse, and the caller then takes the two-sweep
## route.
bigIRT_laplace_person_beta_fused <- function(sdat, posterior, row_effective,
                                             row_context, vary_idx,
                                             grain_size = 64L,
                                             adjoint_covariance = posterior$covariance){
  if(!length(vary_idx)) return(NULL)
  K <- as.integer(sdat$Nscales)
  N <- as.integer(sdat$Nsubs)
  ids <- row_context$ids_int
  if(is.null(ids)) ids <- as.integer(row_context$ids)
  y <- row_context$score
  if(is.null(y)) y <- as.numeric(sdat$score[row_context$rows])
  fixed <- row_context$fixed_ability_int
  if(is.null(fixed))
    fixed <- matrix(as.integer(row_context$fixed_ability), nrow = length(ids), ncol = K)
  lo <- row_effective$loadings
  if(is.null(dim(lo))) lo <- matrix(lo, ncol = K)
  X <- row_context$person_pred
  if(!is.matrix(X)) X <- as.matrix(X)
  vi <- as.integer(vary_idx - 1L)

  ## Grouped by person: no accumulator that scales with N * K^2 * P, and the
  ## sweep runs in parallel over disjoint persons. (The size gate that used to
  ## sit above this belonged to an ungrouped kernel, since removed: it sent
  ## large within-person fits to two sweeps for no reason.) Every row context
  ## carries the grouping; without it the caller takes the two-sweep route.
  if(is.null(row_context$person_row_order) || is.null(row_context$person_row_start))
    return(NULL)
  .Call(`_bigIRT_laplace_person_beta_grouped_cpp_impl`,
    row_context$person_row_order, row_context$person_row_start, y,
    row_effective$eta_row, row_effective$c_row, row_effective$d_row, lo,
    posterior$covariance, adjoint_covariance, X, vi, fixed, N, K, grain_size)
}

bigIRT_laplace_constrained_pars <- function(state, sdat, posterior = NULL, row_context = NULL){
  rows <- seq_len(sdat$Nobs)
  ## Every row, held-out ones too; the fit's own context will do when it
  ## already covers them all, as it does without trainingRows.
  if(is.null(row_context) || !identical(row_context$rows, rows))
    row_context <- bigIRT_laplace_row_context(sdat, rows = rows)
  # Final reporting intentionally materializes the response rows in R.  This
  # keeps the long-row predictor contract explicit and avoids an Rcpp return
  # boundary after a native fit.  The likelihood itself remains native.
  effective <- bigIRT_laplace_row_effective(state, sdat, thetaBase = state$AbilityBase,
    rows = rows, context = row_context)
  personPredsMean <- bigIRT_laplace_person_means_by_id(sdat)
  itemPredsMean <- bigIRT_laplace_item_means(sdat)
  Ability <- state$AbilityBase
  if(sdat$NpersonPreds > 0L) Ability <- Ability + personPredsMean %*% t(state$Abilitybeta)
  for(k in seq_len(sdat$Nscales)){
    fixed <- sdat$fixedAbilityLogical[,k] == 1L
    Ability[fixed,k] <- sdat$Abilitydata[fixed,k]
  }
  first_item_row <- match(seq_len(sdat$Nitems), row_context$items)
  materialized <- list(
    A = effective$loadings[first_item_row,,drop = FALSE],
    B = effective$b_row[first_item_row], C = effective$c_row[first_item_row],
    D = effective$d_row[first_item_row], Ability = Ability,
    itemPredsMean = itemPredsMean, personPredsMean = personPredsMean,
    b_row = effective$b_row, c_row = effective$c_row, d_row = effective$d_row,
    eta_row = effective$eta_row, row_loadings = effective$loadings,
    row_ability = effective$row_ability
  )
  materialized$pcorrect <- bigIRT_icc(effective$eta_row, effective$c_row, effective$d_row)
  ## The probability of the response given: ifelse() without its
  ## response-length bookkeeping (scores are 0/1 here, never NA).
  materialized$p <- 1 - materialized$pcorrect
  right <- which(as.vector(sdat$score[rows]) == 1L)
  materialized$p[right] <- materialized$pcorrect[right]

  out <- list(
    A = materialized$A,
    B = matrix(materialized$B, ncol = 1),
    C = matrix(materialized$C, ncol = 1),
    D = matrix(materialized$D, ncol = 1),
    Ability = materialized$Ability,
    ## The free base abilities, persons within dimension (column major).
    Abilitypars = as.numeric(state$AbilityBase[sdat$fixedAbilityLogical == 0L]),
    AbilityMeanpar = if(sdat$fixedAbilityMean == 0L) as.numeric(state$AbilityMean) else numeric(),
    Abilitybeta = state$Abilitybeta,
    Bpars = as.numeric(state$Bpars),
    BMeanpar = if(sdat$fixedBMean == 0L) state$BMean else numeric(),
    Bbeta = state$Bbeta,
    invspApars = as.numeric(state$invspApars),
    invspAMeanpar = if(sdat$fixedAMean == 0L) state$invspAMean else numeric(),
    invspAbeta = state$invspAbeta,
    logitCpars = as.numeric(state$logitCpars),
    logitCMeanpar = if(sdat$fixedCMean == 0L) state$logitCMean else numeric(),
    logitCbeta = state$logitCbeta,
    logitDpars = as.numeric(state$logitDpars),
    logitDMeanpar = if(sdat$fixedDMean == 0L) state$logitDMean else numeric(),
    logitDbeta = state$logitDbeta,
    itemPredsMean = materialized$itemPredsMean,
    personPredsMean = materialized$personPredsMean,
    b_row = materialized$b_row,
    c_row = materialized$c_row,
    d_row = materialized$d_row,
    eta_row = materialized$eta_row,
    row_loadings = materialized$row_loadings,
    row_ability = materialized$row_ability,
    p = materialized$p,
    pcorrect = materialized$pcorrect
  )
  beta_alias <- bigIRT_laplace_transformed_betas(state, sdat)
  out$Abeta <- beta_alias$Abeta
  out$Bbeta <- beta_alias$Bbeta
  out$Cbeta <- beta_alias$Cbeta
  out$Dbeta <- beta_alias$Dbeta
  if(!is.null(posterior) && !is.null(posterior$covariance)){
    out$sAbilitySD <- matrix(bigIRT_posterior_sd_vector(posterior$covariance),
      nrow = sdat$Nsubs, ncol = sdat$Nscales, byrow = TRUE)
  }
  out
}

## Diagonals of a K x K x N covariance array. Taking them with an lapply over
## persons is a loop over the whole sample for a strided read.
bigIRT_posterior_sd_vector <- function(cov_arr){
  if(is.null(cov_arr)) return(numeric(0))
  K <- dim(cov_arr)[1]; N <- dim(cov_arr)[3]
  sel <- rep((seq_len(K) - 1L) * (K + 1L) + 1L, times = N) +
    rep((seq_len(N) - 1L) * K * K, each = K)
  sqrt(pmax(as.numeric(cov_arr)[sel], 0))
}

## data.table or data.frame of predictors to a plain numeric matrix, without
## unlisting several million values into an intermediate vector first.
## Standard deviations of some columns of a response-length matrix, a column
## at a time (apply() on the column subset copied all of them first).
bigIRT_col_sd <- function(X, cols)
  vapply(as.integer(cols), function(j) stats::sd(X[, j]), numeric(1))

bigIRT_as_numeric_matrix <- function(x){
  m <- if(is.matrix(x)) x else as.matrix(x)
  storage.mode(m) <- "double"
  dimnames(m) <- NULL
  m
}
