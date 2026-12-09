## Score contributions, and score-based tests of covariate relations.
##
## WHAT. For a fitted model, each person's contribution to the score of the
## marginal likelihood -- the derivative of log p(y_i) in the item parameters
## and in the ability distribution's mean -- and the matching observed
## information, response by response. From those alone, any covariate can be
## tested against any item parameter (differential item functioning) or
## against ability, after one fit and without refitting.
##
## HOW. By the Fisher identity, a person's marginal score is the posterior
## expectation of the complete-data score,
##
##   d/dpsi log p(y_i) = E[ d/dpsi log p(y_i | theta) | y_i ],
##
## taken by adaptive Gauss-Hermite quadrature centred at the person's Laplace
## mode (src/agq_backend.cpp, which forms these terms for the fit's gradient
## and writes them out per row). The information is the Louis
## identity on the same nodes. With one node the expectation collapses to the
## mode, which is the plug-in score of a joint (fixed-effects) estimator --
## kept as `nodes = 1` for comparison, not as a recommendation.
##
## WHY THE MARGINAL SCORE. Score-based tests need contributions that have mean
## zero under the null, conditionally on the covariate. The plug-in score
## evaluated at an estimated ability does not: the ability estimate's own error
## (shrinkage, or the incidental-parameter bias of joint ML) leaves a residual
## pattern in theta, and when the covariate is correlated with ability that
## pattern is ordered by the covariate. That is the inflated Type I error
## fixed-effects score tests show under impact, and the reason they have to
## residualise the covariate on estimated ability. The marginal score has
## conditional mean zero when the model is right -- which includes the
## covariate in the ability model (`personPreds`) when ability depends on it.
## Impact is then modelled, not residualised away, and the test keeps its power
## for a covariate that is related to ability (residualising destroys a binary
## covariate that coincides with the ability groups).
##
## THE NULL DISTRIBUTION. Each item's process is tested on its own, with that
## item's other parameters projected out exactly: for tested slots P among the
## item's free slots F, and a covariate basis g,
##
##   U* = sum_u g_u s_uP - I_gF I_FF^-1 sum_u s_uF,
##   V  = I_gg - I_gF I_FF^-1 I_Fg,      LM = U*' V^-1 U* ~ chi2,
##
## sums over the item's responses u, I_.. the summed information. This is
## Neyman's C(alpha) form: valid at any root-n consistent estimate, so the
## item-prior's pull on the fit (which leaves sum_u s_uF slightly off zero) is
## handled rather than assumed away. V^-1 U* is the one-step estimate of the
## covariate's coefficient -- what a refit with the corresponding `BitemPreds`
## (`itemSpecificBetas = TRUE`) would estimate -- with standard error
## sqrt(diag(V^-1)).
##
## The fluctuation (CUSUM) tests are the same construction with g a step
## 1(z <= t) at every breakpoint t. Their classical Brownian-bridge limit needs
## information to accrue uniformly along the ordering, which impact breaks:
## persons ordered by a covariate correlated with ability carry different
## information about an item's discrimination and difficulty, and the
## difficulty's process then carries the discrimination's estimation error in a
## covariate-dependent way. Here the covariance of the projected process is
## computed exactly from the information accrued between breakpoints, and the
## p-value is simulated from it, so no uniformity is assumed.
##
## WHICH INFORMATION. A response's marginal score is exactly the score of the
## Bernoulli p(y_r | y_-r) -- the response given the person's other
## responses -- whose probability is the row's leave-one-out predictive. That
## Bernoulli's Fisher information is the score's variance conditional on the
## other responses: positive semidefinite, free of the response, and the
## default. The observed (Louis) information is the alternative; a single
## response's can be negative, and on thin items (tens of responses) the
## observed efficient information for a discrimination split by a factor can
## collapse while the scores still vary (0.0007 against 0.46 from the outer
## product, LM 1257 on 35 responses). On a simulated thin bank with no
## DIF (50 to 200 responses an item) the tests rejected at .05 as follows:
## expected 3.8-5.5 per cent (discrimination) and 5.0 (intercept); observed
## 4.6-5.8 once the collapsed ones were withheld; outer product 7-12.
##
## WHAT IS LEFT OUT. The coupling between items through shared persons, and
## the ability-side parameters, are not projected out of an item's test. Both
## are O(1/n) per person in the responses a person gives, and omitting a
## nuisance parameter's projection overstates V, so the omission errs
## conservative. Repeated responses of one person to one item are treated as
## separate units, dropping their posterior covariance.

## Kernel slot names: B, the loading on each dimension, C, D.
bigIRT_score_slot_names <- function(K) c("B", if(K == 1L) "A" else paste0("A", seq_len(K)), "C", "D")

## The slots free on at least one item, as 0-based kernel slots, named.
bigIRT_score_free_slots <- function(sdat){
  K <- as.integer(sdat$Nscales)
  ni <- as.integer(sdat$Nitems)
  freeA <- matrix(as.integer(sdat$fixedAlog) == 0L, nrow = ni, ncol = K, byrow = TRUE)
  keep <- c(any(as.integer(sdat$fixedB) == 0L), colSums(freeA) > 0,
    any(as.integer(sdat$fixedClogit) == 0L), any(as.integer(sdat$fixedDlogit) == 0L))
  s <- which(keep) - 1L
  names(s) <- bigIRT_score_slot_names(K)[keep]
  s
}

## Which of the output slots each item has free: Nitems x length(slots) logical.
bigIRT_score_item_free <- function(sdat, slots){
  K <- as.integer(sdat$Nscales); ni <- as.integer(sdat$Nitems)
  freeA <- matrix(as.integer(sdat$fixedAlog) == 0L, nrow = ni, ncol = K, byrow = TRUE)
  all_free <- cbind(as.integer(sdat$fixedB) == 0L, freeA,
    as.integer(sdat$fixedClogit) == 0L, as.integer(sdat$fixedDlogit) == 0L)
  out <- all_free[, as.integer(slots) + 1L, drop = FALSE]
  colnames(out) <- names(slots)
  out
}

## Everything the quadrature kernel needs at a fitted point, rebuilt from the
## fit: the prepared data, the parameter state, the training rows, the prior,
## and each person's Laplace mode and precision, solved afresh at the fitted
## item parameters. Uses `fit$internals` when the fit kept them; otherwise the
## state is read back from `fit$pars`, and checked against the fit's own
## row-level parameters, which a normalised fit no longer matches.
bigIRT_score_setup <- function(fit, cores = 1L, jitter = 1e-6, person_tol = 1e-10,
  exclude_items = NULL, add_preds = NULL, rows = NULL){
  if(!inherits(fit, "bigIRT_fit")) stop("`fit` must be a fit from fitIRT().")
  int <- fit$internals
  sdat <- if(!is.null(int$sdat)) int$sdat else fit$prepared
  if(is.null(sdat)) stop("This fit carries no prepared data.")
  K <- as.integer(sdat$Nscales); N <- as.integer(sdat$Nsubs)
  mat0 <- function(x, nr){
    if(is.null(x) || !length(x)) return(matrix(0, nrow = nr, ncol = 0))
    as.matrix(x)
  }
  state <- int$state
  if(is.null(state)){
    p <- fit$pars
    state <- list(
      AbilityMean = if(as.integer(sdat$fixedAbilityMean) == 0L && length(p$AbilityMeanpar))
        as.numeric(p$AbilityMeanpar) else rep_len(as.numeric(sdat$AbilityMeandat), K),
      Abilitybeta = if(length(p$Abilitybeta)) as.matrix(p$Abilitybeta) else matrix(0, K, 0),
      invspApars = as.numeric(p$invspApars), invspAbeta = mat0(p$invspAbeta, 1L),
      Bpars = as.numeric(p$Bpars), Bbeta = mat0(p$Bbeta, 1L),
      logitCpars = as.numeric(p$logitCpars), logitCbeta = mat0(p$logitCbeta, 1L),
      logitDpars = as.numeric(p$logitDpars), logitDbeta = mat0(p$logitDbeta, 1L))
  }
  ## The training rows by default; other rows (held-out persons, R/modify.R)
  ## on request.
  rc <- if(is.null(rows)) bigIRT_laplace_row_context(sdat) else bigIRT_laplace_row_context(sdat, rows = as.integer(rows))
  if(!length(rc$rows)) stop("This fit has no training responses.")
  ## The state must reproduce the fit's own row-level item parameters. A fit
  ## with normalise = TRUE moves those (and the person side) onto another
  ## metric while the raw item parameters stay put, so the two no longer
  ## describe one model and nothing computed from them would mean anything.
  ## Checked on each item's first response and 20,000 others: a fit on
  ## another metric is off on every row, and checking every row would cost a
  ## response-level copy of each row parameter, on every purification pass.
  if(is.null(int$state) && !is.null(fit$pars$b_row)){
    it_r <- sdat$item[rc$rows]
    pick <- sort(unique(c(match(unique(it_r), it_r),
      round(seq(1, length(it_r), length.out = min(length(it_r), 2e4L))))))
    chk <- rc$rows[pick]
    eff <- bigIRT_laplace_row_effective(state, sdat, thetaBase = matrix(0, N, K), rows = chk)
    b_fit <- as.numeric(fit$pars$b_row[chk])
    rl <- fit$pars$row_loadings
    l_fit <- if(is.matrix(rl)) rl[chk, , drop = FALSE] else matrix(as.numeric(rl), ncol = K)[chk, , drop = FALSE]
    gap <- max(abs(as.numeric(eff$b_row) - b_fit) / (1 + abs(b_fit)),
      abs(as.matrix(eff$loadings) - l_fit) / (1 + abs(l_fit)))
    if(!is.finite(gap) || gap > 1e-6)
      stop("The fit's parameters no longer reproduce its own row-level parameters (",
        signif(gap, 3), " apart); a fit with normalise = TRUE does this. Refit with ",
        "normalise = FALSE, or with keepInternals = TRUE.")
  }
  ## Responses to excluded items are held out: they stay in the scoring pass
  ## but leave every person's posterior (anchoring on the rest; see
  ## bigIRT_score_refit_ability). A person left with none has the prior as
  ## posterior.
  hold <- rc$items %in% as.integer(exclude_items)
  if(all(hold)) stop("Excluding those items leaves no responses.")
  person_pred <- rc$person_pred
  ability_beta <- state$Abilitybeta
  if(!length(ability_beta)) ability_beta <- matrix(0, nrow = K, ncol = 0)
  if(ncol(person_pred) == 0L){
    person_pred <- matrix(0, nrow = nrow(person_pred), ncol = 1L)
    ability_beta <- matrix(0, nrow = K, ncol = 1L)
  }
  prior_mean <- matrix(rep(rep_len(as.numeric(state$AbilityMean), K), each = N), nrow = N)
  prior_prec <- if(!is.null(int$priorPrecision)) int$priorPrecision else
    bigIRT_laplace_prior_mats(sdat, jitter = jitter)$precision_array
  theta_init <- fit$personPosterior$mode
  if(is.null(theta_init) || !identical(dim(as.matrix(theta_init)), c(N, K)))
    theta_init <- matrix(0, N, K)
  bigIRT_local_threads(cores)
  grain <- bigIRT_laplace_subject_grain(N, cores)
  A_signed <- rc$A_signed %||% bigIRT_laplace_signed_A(sdat)
  args <- list(id = rc$ids, score = sdat$score[rc$rows],
    person_pred = person_pred,
    fixed_ability = rc$fixed_ability_int %||% rc$fixed_ability,
    fixed_ability_value = rc$fixed_ability_value,
    A_ref = rc$A_ref, A_fixed_value = rc$fixed_A_value,
    A_pred = rc$A_pred, A_signed = A_signed,
    B_ref = rc$B_ref, B_fixed_value = rc$B_fixed_value, B_pred = rc$B_pred,
    C_ref = rc$C_ref, C_fixed_value = rc$C_fixed_value, C_pred = rc$C_pred,
    D_ref = rc$D_ref, D_fixed_value = rc$D_fixed_value, D_pred = rc$D_pred,
    Abilitybeta = ability_beta, invspApars = state$invspApars, invspAbeta = mat0(state$invspAbeta, 1L),
    Bpars = state$Bpars, Bbeta = mat0(state$Bbeta, 1L),
    logitCpars = state$logitCpars, logitCbeta = mat0(state$logitCbeta, 1L),
    logitDpars = state$logitDpars, logitDbeta = mat0(state$logitDbeta, 1L),
    prior_mean = prior_mean, prior_precision = prior_prec,
    free_mask = 1L - sdat$fixedAbilityLogical, grain_size = grain)
  ## Predictors added to the ability regression after the fit (`adjust` in
  ## scoreTest), one row per training response, their coefficients starting
  ## at zero for bigIRT_score_refit_ability to estimate with the items held.
  P_real <- if(isTRUE(sdat$NpersonPreds > 0)) as.integer(sdat$NpersonPreds) else 0L
  pred_names <- if(P_real > 0L) colnames(as.matrix(state$Abilitybeta)) %||% paste0("pred", seq_len(P_real)) else character(0)
  if(length(add_preds)){
    add_preds <- as.matrix(add_preds)
    if(nrow(add_preds) != length(rc$rows))
      stop("Added ability predictors need one row per training response.")
    zero <- matrix(0, K, ncol(add_preds))
    if(P_real > 0L){
      args$person_pred <- cbind(args$person_pred, add_preds)
      args$Abilitybeta <- cbind(args$Abilitybeta, zero)
    } else {
      args$person_pred <- add_preds
      args$Abilitybeta <- zero
    }
    P_real <- P_real + ncol(add_preds)
    pred_names <- c(pred_names, colnames(add_preds) %||% paste0("added", seq_len(ncol(add_preds))))
  }
  ## The person modes (the quadrature's centres) come from the rows that are
  ## not held out.
  args_post <- if(any(hold)) bigIRT_score_args_rows(args, !hold) else args
  post <- do.call(bigIRT_laplace_person_step_block_cpp_impl, c(args_post, list(
    theta_init = theta_init, jitter = jitter, max_attempts = 8L, max_iter = 100L,
    tol = person_tol, keep_covariance = FALSE)))
  if(!all(post$converged))
    warning(sum(!post$converged), " person modes did not converge; their scores are ",
      "taken at the last iterate.", call. = FALSE)
  list(sdat = sdat, state = state, rc = rc, args = args, args_post = args_post,
    hold = as.integer(hold), posterior = post, K = K, N = N,
    prior_mean = prior_mean, prior_prec = prior_prec, P_real = P_real, pred_names = pred_names)
}

## The per-row kernel arguments restricted to some rows.
bigIRT_score_args_rows <- function(args, keep){
  rowwise <- c("id", "score", "person_pred", "fixed_ability", "fixed_ability_value",
    "A_ref", "A_fixed_value", "A_pred", "B_ref", "B_fixed_value", "B_pred", "C_ref", "C_fixed_value", "C_pred", "D_ref", "D_fixed_value",
    "D_pred")
  for(nm in rowwise){
    x <- args[[nm]]
    args[[nm]] <- if(is.matrix(x)) x[keep, , drop = FALSE] else x[keep]
  }
  args
}

## One quadrature pass at the setup's person modes (bigIRT_score_setup): the
## kernel's data arguments, the modes and precisions it centres on, the rule,
## and whatever the caller asks for in `...`. `post = TRUE` takes the rows the
## posteriors come from (all but the held-out ones).
bigIRT_score_agq <- function(st, rule, ..., post = FALSE)
  do.call(bigIRT_agq_fg_cpp_impl, c(if(post) st$args_post else st$args, list(
    theta_mode = st$posterior$theta_mode, precision = st$posterior$precision,
    rule = rule, ...)))

## The quadrature rule for scoring: the fit's own rule when it was refined by
## quadrature, the default rule otherwise, or `nodes` per dimension. One node
## puts the expectation at the mode (the plug-in score).
bigIRT_score_rule <- function(fit, K, nodes = NULL){
  if(!is.null(nodes) && as.integer(nodes) == 1L){
    Z <- lapply(seq_len(K), function(d) matrix(0, 1L, d))
    return(structure(list(Z = Z, log_weights = rep(list(0), K), groups = vector("list", K),
      coefs = vector("list", K), desc = rep("mode", K)), class = "bigIRT_agq_rules"))
  }
  r <- fit$laplaceStatus$agq_rule
  if(is.null(nodes) && identical(fit$laplaceStatus$marginal, "agq") && !is.null(r))
    return(bigIRT_agq_rules(K, nodes = r$nodes, points = r$points, inflate = r$inflate,
      pairs = isTRUE(r$pairs), nodes3 = r$nodes3 %||% 0L))
  bigIRT_agq_rules(K, nodes = nodes)
}

## Each person's score in the ability mean, P0 (E[theta] - mu), and its Louis
## information, P0 - P0 Cov[theta] P0, from a quadrature pass that returned
## posterior moments (want_person = TRUE). Returns N x K scores and the
## information packed by column of the upper triangle, N x K(K + 1)/2.
bigIRT_score_person_terms <- function(aq, st){
  K <- st$K; N <- st$N
  eap <- matrix(aq$eap, N, K); pc <- aq$post_cov; P0a <- st$prior_prec
  P0_at <- function(i) if(length(dim(P0a)) == 3L) matrix(P0a[, , i], K, K) else matrix(P0a, K, K)
  pm <- st$args$prior_mean
  smu <- matrix(0, N, K); imu <- matrix(0, N, K * (K + 1L) / 2L)
  for(i in seq_len(N)){
    P0 <- P0_at(i); Ci <- matrix(pc[, , i], K, K)
    smu[i, ] <- P0 %*% (eap[i, ] - pm[i, ])
    I <- P0 - P0 %*% Ci %*% P0
    imu[i, ] <- I[upper.tri(I, diag = TRUE)]
  }
  list(eap = eap, post_cov = pc, score = smu, info = imu)
}

## Re-estimate the ability distribution's mean (when the fit estimated it) and
## the person-covariate coefficients -- the fit's own and any added after it --
## with the item parameters held, by Newton on the quadrature marginal plus the
## fit's penalty on them. Used after excluding items (the anchors alone set the
## ability side) and after adding a covariate's basis (`adjust`).
##
## Predictors constant within person enter through each person's score in the
## ability mean and its Louis information, exact Newton. A predictor that
## varies within person moves each response's ability on its own, so its score
## is summed over the person's responses (linear-predictor score times loading
## times value) and the step uses the outer product of the per-person scores,
## whose root is the same. Updates st$args and st$args_post (prior mean,
## coefficients) and the posterior.
##
## With `est_sd`, the ability SDs are re-estimated too (EM, correlation held).
## A fit identifies its scale by fixing the ability SD; with the items held
## the items fix it instead, and a covariate added after the fit takes up part
## of the variance the fit attributed to the residual, which must then shrink
## to stay on the items' metric. Measured: 1 SD of impact on a step, added
## after a fit without it, put the residual SD at .89 to .91 over six
## datasets, against sqrt(1 / 1.25) = .894; the adjusted tests matched those
## of a refit with the covariate (p values correlating 1.000).
##
## The iteration converges linearly. EM for the SD does so at the fraction of
## its information that is missing (successive changes shrank by .69 with
## eight responses per person and .85 with four: 33 and 67 iterations); the
## outer-product steps taken when predictors vary within person have a slow
## mode of their own (.84 and .82 on Mindsteps, the latter 93 iterations);
## and the two are coupled. Extrapolating each on its own (Aitken) works
## when one is slow and fights when both are, ending further from the
## optimum after 50 iterations than plain iteration. So the whole vector --
## mean, coefficients, log SDs -- is extrapolated jointly by SQUAREM
## (Varadhan & Roland, 2008, scheme S3): two plain passes, a step along their
## squared extrapolation, and a pass from there. Never next to a capped
## step, which is far from the asymptotic regime (extrapolating capped steps
## can throw the SD to 59, and the iteration then does not converge); the step
## length is capped, and a point that moves an SD by more than a factor of
## two, or whose next pass is no closer to a fixed point than the plain one,
## is not taken.
bigIRT_score_refit_ability <- function(st, rule, maxit = 50L, tol = 1e-7, jitter = 1e-6,
  est_sd = FALSE, accelerate = TRUE, max_alpha = 50){
  sdat <- st$sdat; K <- st$K; N <- st$N
  free_mean <- as.integer(sdat$fixedAbilityMean) == 0L
  P <- as.integer(st$P_real %||% 0L)
  if(!free_mean && P == 0L && !isTRUE(est_sd)) return(st)
  ap <- st$args_post
  ## (The whole matrix when it is all the fit's predictors: subsetting every
  ## column would copy it.)
  Xr <- if(P > 0L){
    pm <- ap$person_pred
    if(!is.matrix(pm)) pm <- as.matrix(pm)
    if(ncol(pm) == P) pm else pm[, seq_len(P), drop = FALSE]
  } else NULL
  first <- if(P > 0L) match(ap$id, ap$id) else integer(0)
  xvar <- if(P > 0L) bigIRT_laplace_person_pred_varies(Xr, ap$id, first = first) else logical(0)
  varies <- any(xvar)
  if(!varies){
    Xp <- NULL
    if(P > 0L){
      Xp <- matrix(0, N, P)
      sm <- rowsum(Xr, ap$id, reorder = TRUE); ii <- as.integer(rownames(sm))
      Xp[ii, ] <- sm / tabulate(ap$id, N)[ii]
    }
    X <- cbind(if(free_mean) matrix(1, N, 1) else NULL, Xp)
  } else {
    keep <- st$hold == 0L
    lo <- bigIRT_laplace_row_effective(st$state, sdat, thetaBase = matrix(0, N, K),
      rows = st$rc$rows, context = st$rc)$loadings[keep, , drop = FALSE]
    free_k <- as.matrix(ap$fixed_ability) == 0
    ## By column: the mean and the predictors constant within person enter
    ## by person, their weight factoring out of the person's sum; only the
    ## ones that vary need the responses. The response-length product of the
    ## whole predictor matrix, made for every dimension on every pass, would
    ## be the largest allocation of a purified DIF screen.
    xv <- c(if(free_mean) FALSE, xvar)
    Xpc <- matrix(0, N, length(xv))
    ## (Constant within person, so each person's first response holds it.)
    f1 <- which(first == seq_along(first)); p1 <- ap$id[f1]
    for(j in which(!xv)) Xpc[p1, j] <- if(free_mean && j == 1L) 1 else Xr[f1, j - free_mean]
    X <- NULL
  }
  nc <- if(varies) length(xv) else if(is.null(X)) 0L else ncol(X)
  ## Shared or fixed coefficients (abilityBetaMap) stay so: the step is taken
  ## in the free coefficients, Tm mapping them onto the K x nc entries
  ## ((k - 1) * nc + column). A predictor added here (adjust) is shared across
  ## the dimensions when the fit shares any; left free, it would take a group
  ## difference specific to one dimension that the fit deliberately does not.
  tied <- nc > 0L && P > 0L && !bigIRT_beta_identity(sdat)
  if(tied){
    Pfit <- as.integer(sdat$NpersonPreds)
    m0 <- matrix(bigIRT_beta_map(sdat), K, Pfit)
    mm <- matrix(0L, K, nc); nf <- 0L
    if(free_mean){ mm[, 1] <- seq_len(K); nf <- K }
    off <- if(free_mean) 1L else 0L
    pk <- min(Pfit, P)
    if(pk > 0L){
      mf <- m0[, seq_len(pk), drop = FALSE]
      mm[, off + seq_len(pk)] <- ifelse(mf > 0L, mf + nf, 0L)
      nf <- nf + max(c(0L, mf))
    }
    ## A predictor added here takes the pattern most of the fit's own
    ## predictors have: under improveModel's commonEffects, one effect shared
    ## by a partition's dimensions, or each general dimension's own and none
    ## on a group dimension. Shared across every dimension instead, a
    ## covariate added after a fit with a group dimension takes an effect on
    ## the group dimension that the model does not have: on a simulated
    ## testlet, 0.61 on both dimensions where a refit puts 0.91 on the
    ## general one and none on the group, and the DIF tests under it
    ## correlate .31 with a refit's on the items without DIF (1.000 in one
    ## dimension). test-score-adjust-map.R.
    if(P > Pfit){
      key <- apply(m0, 2L, function(v){ z <- v > 0L
        paste(c(as.integer(z), if(sum(z) > 1L && length(unique(v[z])) == 1L) "shared" else "own"), collapse = "") })
      pat <- m0[, match(names(which.max(table(key))), key)]
      z <- pat > 0L; shared <- sum(z) > 1L && length(unique(pat[z])) == 1L
      for(p in (Pfit + 1L):P){
        if(shared){ nf <- nf + 1L; mm[z, off + p] <- nf } else { mm[z, off + p] <- nf + seq_len(sum(z)); nf <- nf + sum(z) }
      }
    }
    mvec <- as.integer(t(mm))
    Tm <- matrix(0, K * nc, nf); Tm[cbind(which(mvec > 0L), mvec[mvec > 0L])] <- 1
    first <- match(seq_len(nf), mvec)
  }
  ## The fit's own penalty on these (R/laplaceBackend.R): the mean's
  ## hyperprior and the coefficients' N(0, betaScale^2), both under `priors`.
  ## Without them the re-estimate sits off the fit's optimum even on the full
  ## data, by the prior's pull (about 1e-3 on 600 persons).
  pri <- isTRUE(as.logical(sdat$dopriors))
  mu0 <- rep_len(as.numeric(sdat$AbilityMeandat), K)
  mu_sd <- pmax(rep_len(as.numeric(sdat$AbilityMeanSD), K), 1e-8)
  bsc <- as.numeric(sdat$betaScale)
  P0_of <- function(pa) if(length(dim(pa)) == 3L) matrix(pa[, , 1], K, K) else matrix(pa, K, K)
  sd_of <- function(st) sqrt(diag(solve(P0_of(st$prior_prec))))
  R0 <- stats::cov2cor(solve(P0_of(st$prior_prec)))
  ## No jitter on Sig: it is positive definite by construction, and a jitter
  ## of 1e-6 would put a floor of 1e-6 / (2 SD^2) under every SD change, above
  ## the tolerance for any SD below .7.
  set_sd <- function(st, sdv){
    pa <- bigIRT_prior_precision_array(solve(diag(sdv, K) %*% R0 %*% diag(sdv, K)), Nsubs = N, K = K)
    st$prior_prec <- pa; st$args$prior_precision <- pa; st$args_post$prior_precision <- pa
    st
  }
  solve_posterior <- function(st){
    st$args_post$prior_mean <- st$args$prior_mean
    st$args_post$Abilitybeta <- st$args$Abilitybeta
    st$posterior <- do.call(bigIRT_laplace_person_step_block_cpp_impl, c(st$args_post, list(
      theta_init = st$posterior$theta_mode, jitter = jitter, max_attempts = 8L, max_iter = 100L,
      tol = 1e-10, keep_covariance = FALSE)))
    st
  }
  ## One pass: a Newton (or outer-product) step for the mean and coefficients,
  ## an EM step for the SDs, the posterior modes at the new values.
  pass <- function(st){
    if(!varies){
      aq <- bigIRT_score_agq(st, rule, want_person = TRUE, post = TRUE)
      if(nc > 0L){
        pt <- bigIRT_score_person_terms(aq, st)
        U <- bigIRT_score_kron_s(X, pt$score, seq_len(K))
        H <- bigIRT_score_kron(X, X, pt$info, seq_len(K), seq_len(K))
      }
    } else {
      aq <- bigIRT_score_agq(st, rule, row_out = 1L, slot_out = integer(0),
        want_person = isTRUE(est_sd), post = TRUE)
      seta <- aq$row_scores[, 1]
      Ui <- matrix(0, N, K * nc)
      idp <- st$args_post$id
      for(k in seq_len(K)){
        wk <- lo[, k] * seta * free_k[, k]
        sk <- rowsum(wk, idp, reorder = TRUE); ii <- as.integer(rownames(sk))
        for(j in seq_len(nc)) Ui[ii, (k - 1L) * nc + j] <- if(!xv[j]) Xpc[ii, j] * sk[, 1] else
          rowsum(Xr[, j - free_mean] * wk, idp, reorder = TRUE)[, 1]
      }
      U <- colSums(Ui); H <- crossprod(Ui)
    }
    if(tied){
      ## In the free coefficients, each with its prior once.
      Uf <- as.numeric(crossprod(Tm, U)); Hf <- crossprod(Tm, H %*% Tm)
      if(pri){
        cur <- cen <- prec <- numeric(K * nc)
        for(k in seq_len(K)){
          ix <- (k - 1L) * nc + seq_len(nc)
          cur[ix] <- c(if(free_mean) st$args$prior_mean[1, k], st$args$Abilitybeta[k, seq_len(P)])
          cen[ix] <- c(if(free_mean) mu0[k], rep(0, P))
          prec[ix] <- c(if(free_mean) 1 / mu_sd[k]^2, rep(if(bsc > 0) 1 / bsc^2 else 0, P))
        }
        Uf <- Uf - prec[first] * (cur[first] - cen[first])
        Hf[cbind(seq_along(first), seq_along(first))] <- Hf[cbind(seq_along(first), seq_along(first))] + prec[first]
      }
      step <- as.numeric(Tm %*% (bigIRT_score_pinv(Hf)$inv %*% Uf))
    } else {
      if(nc > 0L && pri) for(k in seq_len(K)){
        ix <- (k - 1L) * nc + seq_len(nc)
        cur <- c(if(free_mean) st$args$prior_mean[1, k], if(P > 0L) st$args$Abilitybeta[k, seq_len(P)])
        cen <- c(if(free_mean) mu0[k], if(P > 0L) rep(0, P))
        prec <- c(if(free_mean) 1 / mu_sd[k]^2, if(P > 0L) rep(if(bsc > 0) 1 / bsc^2 else 0, P))
        U[ix] <- U[ix] - prec * (cur - cen)
        H[cbind(ix, ix)] <- H[cbind(ix, ix)] + prec
      }
      step <- if(nc > 0L) as.numeric(bigIRT_score_pinv(H)$inv %*% U) else 0
    }
    ## The outer-product step is not exact Newton; keep an early one from
    ## overshooting on an ability scale.
    capped <- varies && max(abs(step)) > 1
    if(capped) step <- step / max(abs(step))
    if(nc > 0L) for(k in seq_len(K)){
      d <- step[(k - 1L) * nc + seq_len(nc)]
      if(free_mean){ st$args$prior_mean[, k] <- st$args$prior_mean[, k] + d[1]; d <- d[-1] }
      if(P > 0L) st$args$Abilitybeta[k, seq_len(P)] <- st$args$Abilitybeta[k, seq_len(P)] + d
    }
    ## EM for the SDs, from this pass's posterior moments of the base ability
    ## about its prior mean, the correlation held.
    sd_change <- 0
    if(isTRUE(est_sd)){
      eap <- matrix(aq$eap, N, K); pc <- aq$post_cov
      dv <- eap - matrix(st$args$prior_mean, N, K)
      Mv <- crossprod(dv) / N + matrix(rowMeans(matrix(pc, K * K, N)), K, K)
      sd_old <- sd_of(st)
      sd_new <- sqrt(pmax(diag(Mv), 1e-6))
      sd_change <- max(abs(sd_new / sd_old - 1))
      st <- set_sd(st, sd_new)
    }
    list(st = solve_posterior(st), step = max(abs(step)), sd_change = sd_change, capped = capped)
  }
  ## The parameters as one vector, and back.
  sd_ix <- if(isTRUE(est_sd)) (if(free_mean) K else 0L) + K * P + seq_len(K) else integer(0)
  theta_of <- function(st) c(if(free_mean) st$args$prior_mean[1, ],
    if(P > 0L) as.numeric(st$args$Abilitybeta[, seq_len(P), drop = FALSE]),
    if(isTRUE(est_sd)) log(sd_of(st)))
  set_theta <- function(st, th){
    j <- 0L
    if(free_mean){ for(k in seq_len(K)) st$args$prior_mean[, k] <- th[k]; j <- K }
    if(P > 0L) st$args$Abilitybeta[, seq_len(P)] <- matrix(th[j + seq_len(K * P)], K, P)
    if(isTRUE(est_sd)) st <- set_sd(st, exp(th[sd_ix]))
    solve_posterior(st)
  }
  trace <- list(); it <- 0L; n_accel <- 0L; conv <- FALSE
  record <- function(p, alpha = NA_real_){
    it <<- it + 1L
    trace[[it]] <<- c(step = p$step, sd_change = p$sd_change, capped = p$capped, alpha = alpha,
      sd = sd_of(p$st))
    conv <<- p$step < tol && p$sd_change < 10 * tol
  }
  resid <- function(p) max(p$step, p$sd_change)
  while(it < maxit){
    st0 <- st
    p1 <- pass(st0); record(p1); st <- p1$st
    if(conv || it >= maxit) break
    p2 <- pass(st); record(p2); st <- p2$st
    if(conv || it >= maxit) break
    if(!isTRUE(accelerate) || p1$capped || p2$capped) next
    th0 <- theta_of(st0); th1 <- theta_of(p1$st); th2 <- theta_of(p2$st)
    r <- th1 - th0; v <- th2 - 2 * th1 + th0
    nr <- sqrt(sum(r^2)); nv <- sqrt(sum(v^2))
    if(!(nv > 0) || !is.finite(nr / nv)) next
    alpha <- max(-nr / nv, -max_alpha)
    if(alpha > -1) next
    thp <- th0 - 2 * alpha * r + alpha^2 * v
    if(!all(is.finite(thp)) || any(abs(thp[sd_ix] - th2[sd_ix]) > log(2))) next
    p3 <- pass(set_theta(st0, thp)); record(p3, alpha)
    if(!p3$capped && is.finite(resid(p3)) && resid(p3) <= resid(p2)){
      st <- p3$st; n_accel <- n_accel + 1L
    } else conv <- FALSE
    if(conv) break
  }
  st$prior_mean <- st$args$prior_mean
  st$ability_sd <- sd_of(st)
  st$refit_iter <- it; st$refit_converged <- conv; st$refit_accel <- n_accel
  st$refit_trace <- do.call(rbind, trace)
  st
}

## The fast post-hoc adjustment. The fit's own coefficients are held and only
## the added ones estimated, by Newton on the quadrature marginal with each
## person's Louis information: a regression of the posterior means on the
## added basis, corrected for their shrinkage. Without that correction the
## regression recovers only about the reliability's share of the impact (.71
## of 1.01 with ten items per person, .87 of .96 with forty).
##
## The residual variance starts from a decomposition -- the held items fix the
## metric, so the fit's residual variance is split between the added
## covariate's fitted part and what remains -- and is then solved exactly:
## its gradient is the Fisher identity's, sum_i (E[(theta_i - mu_i)^2 | y_i] -
## s2) / (2 s2^2), from the same pass's posterior means and variances, and the
## root is found by secant steps on it (the EM step when a secant step is not
## safe). The decomposition alone is close at moderate impact (within .003 to
## .006 SD of the full re-estimate at 1 SD of impact) but .07 to .10 off at
## 3.5 SD with ten items, where the fit's normal ability distribution does not
## have the total variance the decomposition assumes, and the tests go with
## it (40 per cent of clean items rejected, against 15 for the full one).
## Newton and secant both converge superlinearly, so a few passes.
##
## Returns NULL -- the caller then takes the full re-estimation -- when the
## added basis varies within person (no person-level Newton step), K > 1, or
## the residual variance falls below a twentieth of the fit's.
bigIRT_score_adjust_fast <- function(st, rule, q, maxit = 20L, tol = 1e-5){
  K <- st$K; N <- st$N
  if(K != 1L || q < 1L) return(NULL)
  idx <- st$P_real - q + seq_len(q)
  ap <- st$args_post
  Xr <- as.matrix(ap$person_pred)[, idx, drop = FALSE]
  if(any(bigIRT_laplace_person_pred_varies(Xr, ap$id))) return(NULL)
  nresp <- tabulate(ap$id, N); has <- nresp > 0L
  Xp <- matrix(0, N, q)
  sm <- rowsum(Xr, ap$id, reorder = TRUE); ii <- as.integer(rownames(sm))
  Xp[ii, ] <- sm / nresp[ii]
  sdat <- st$sdat
  bsc <- as.numeric(sdat$betaScale)
  prec_b <- if(isTRUE(as.logical(sdat$dopriors)) && bsc > 0) 1 / bsc^2 else 0
  p0_of <- function(pa) if(length(dim(pa)) == 3L) pa[1, 1, 1] else pa[1]
  var_fit <- 1 / p0_of(st$prior_prec); var_cur <- var_fit

  trace <- vector("list", maxit); conv <- FALSE
  for(it in seq_len(maxit)){
    aq <- bigIRT_score_agq(st, rule, want_person = TRUE, post = TRUE)
    sv <- var_cur
    dev <- as.numeric(aq$eap) - st$args$prior_mean[, 1]
    pv <- as.numeric(aq$post_cov)
    gam <- st$args$Abilitybeta[1, idx]
    ## Gradients, exact by the Fisher identity: the added coefficients', and
    ## the residual variance's (zero where EM would stop).
    U <- colSums(Xp * dev) / sv - prec_b * gam
    g <- sum(dev^2 + pv - sv) / (2 * sv^2)
    ## Curvature by Louis: the coefficients' block exactly; the variance's and
    ## the cross term need the posterior's third and fourth moments, taken from
    ## a normal posterior with the same mean and variance. Only the curvature
    ## is approximate, so the iteration still stops at the exact maximum.
    Hgg <- -crossprod(Xp * (1 / sv - pv / sv^2), Xp) - diag(prec_b, q)
    Hgs <- colSums(Xp * (dev * pv / sv^3 - dev / sv^2))
    Hss <- sum(1 / (2 * sv^2) - (dev^2 + pv) / sv^3 + (dev^2 * pv + pv^2 / 2) / sv^4)
    H <- rbind(cbind(Hgg, Hgs), c(Hgs, Hss))
    joint <- it > 1L && all(is.finite(H)) && max(eigen(H, symmetric = TRUE, only.values = TRUE)$values) < 0
    if(joint){
      d <- -as.numeric(solve(H, c(U, g)))
      step <- d[seq_len(q)]; dv <- d[q + 1L]
    } else {
      step <- -as.numeric(solve(Hgg, U))
      dv <- if(it == 1L) NA_real_ else sum(dev^2 + pv) / N - sv
    }
    if(it > 1L && max(abs(step)) < tol && abs(dv) / sv < tol){ conv <- TRUE; break }
    gam <- gam + step
    st$args$Abilitybeta[1, idx] <- gam
    var_new <- if(it == 1L){
      ## The first value by decomposition, a close start at moderate impact.
      f <- as.numeric(Xp %*% gam)[has]
      var_fit - mean((f - mean(f))^2)
    } else sv + sign(dv) * min(abs(dv), sv / 2)
    if(!is.finite(var_new) || var_new < var_fit / 20) return(NULL)
    var_cur <- var_new
    h <- if(is.na(dv)) 0 else dv
    pa <- bigIRT_prior_precision_array(matrix(1 / var_cur, 1, 1), Nsubs = N, K = 1L)
    st$prior_prec <- pa; st$args$prior_precision <- pa; st$args_post$prior_precision <- pa
    st$args_post$Abilitybeta <- st$args$Abilitybeta
    st$posterior <- do.call(bigIRT_laplace_person_step_block_cpp_impl, c(st$args_post, list(
      theta_init = st$posterior$theta_mode, jitter = 1e-6, max_attempts = 8L, max_iter = 100L,
      tol = 1e-10, keep_covariance = FALSE)))
    trace[[it]] <- c(step = max(abs(step)), h_rel = h / var_cur, sd = sqrt(var_cur))
  }
  st$prior_mean <- st$args$prior_mean
  st$ability_sd <- sqrt(var_cur)
  st$refit_iter <- it; st$refit_converged <- conv; st$refit_accel <- 0L
  st$refit_trace <- do.call(rbind, trace[seq_len(it - conv)])
  st
}

#' Score contributions of a fitted model
#'
#' Each response's contribution to the score of the marginal likelihood in
#' its item's parameters, with the matching observed information, and each
#' person's contribution to the score in the ability distribution's mean. They
#' are what score-based tests of differential item functioning and of ability
#' covariates are built from (see [scoreTest()]), and they can be summed by any
#' grouping for other diagnostics.
#'
#' A person's marginal score is the posterior expectation of the
#' complete-data score (the Fisher identity), taken here by adaptive
#' Gauss-Hermite quadrature centred at the person's Laplace mode; the
#' information is the Louis identity on the same nodes. Under the fitted model
#' these contributions have mean zero for every person, conditionally on the
#' person's covariates, which is the property score-based tests rest on. The
#' plug-in score at an estimated ability does not have it: the ability
#' estimate's own error leaves a residual pattern in ability, and when a
#' covariate is related to ability that pattern is ordered by the covariate.
#' `nodes = 1` returns that plug-in score, at the posterior mode, for
#' comparison.
#'
#' The scores are those of the quadrature marginal, so they sum to (nearly)
#' zero over an item's responses only when the item parameters sit at that
#' marginal's optimum. A fit that ended on the Laplace objective (the default
#' for a one-dimensional 2PL) is close to it but not at it; [scoreTest()]
#' allows for the gap, but with few responses per person a fit refined with
#' `irtControl(refine = "agq")` is the cleaner basis. Measured with ten items per
#' person, 5,000 persons and a covariate related to ability: refining shrank
#' the item score sums fifteenfold and moved the LM test's false-positive rate
#' from 5.3 to 4.0 per cent (600 tests each).
#'
#' Scores are in the coordinates the model is estimated in, which are also the
#' ones item covariate effects act on: `B` is the intercept in
#' \eqn{\eta = a'\theta - B} (positive is harder); `A` the loading's raw
#' coordinate (softplus link, or the loading itself when signed); `C` and `D`
#' the logits of the half-range asymptote links.
#'
#' @param fit A fit from [fitIRT()], by either estimator, with
#'   `normalise = FALSE` (or `keepInternals = TRUE`).
#' @param nodes Integer. Quadrature nodes per dimension. Default: the fit's own
#'   rule if it was refined by quadrature, otherwise 9, 7 and 5 for one to
#'   three dimensions and the anchored pairwise rule beyond. `1` gives the
#'   plug-in score at the posterior mode.
#' @param information Logical. Also return each response's observed
#'   information in its item's slots. Default TRUE.
#' @param cores Integer. Threads for the person-level kernels.
#' @param exclude Optional item labels whose responses are held out of every
#'   person's posterior -- the anchoring step of DIF purification (see
#'   `purify` in [scoreTest()]). The ability distribution's mean (if the fit
#'   estimated it) and the person-covariate coefficients are then
#'   re-estimated on the remaining items, the item parameters held, since the
#'   excluded items' DIF pulled on them too. Held-out responses are still
#'   scored (column `held`), each against the posterior from the remaining
#'   items with its own likelihood added, as if it were the person's only
#'   other response.
#'
#' @return An object of class `bigIRT_scores`, a list with
#'   \describe{
#'   \item{`rows`}{A data.table, one row per training response: `row` (its
#'     row in the data passed to [fitIRT()]), `id`, `Item`, internal indices
#'     `person` and `item`, the response `y`, the score in each free parameter
#'     type (`B`, `A` or `A1`, `A2`, ..., `C`, `D`; zero where the response's
#'     item has that parameter fixed), `eta`, the score in the linear
#'     predictor (for the 2PL, the response minus its posterior-expected
#'     probability), `ppred`, the probability of a correct response given the
#'     person's other responses (the row's leave-one-out posterior
#'     predictive), and, with `information`, the observed information entries
#'     `I.<a>.<b>`.}
#'   \item{`persons`}{A data.table per person: `id`, `person`, the posterior
#'     mean and SD of (base) ability on each dimension, the score in the
#'     ability mean (`mu`, `mu1`, ...) and its information `Imu.<k>.<l>`.}
#'   \item{`slots`, `K`, `rule`, `item_free`, `item_labels`, `id_name`,
#'     `item_name`}{Bookkeeping used by [scoreTest()].}
#'   }
#'
#' @seealso [scoreTest()]
#' @examples
#' set.seed(1)
#' sim <- simIRT(Nsubs = 300, Nitems = 15, NitemsAnswered = 15, ASD = .2, BSD = 1,
#'   logitCMean = -20, logitCSD = 0)
#' d <- as.data.frame(sim$dat)
#' d$group <- d$id %% 2
#' ## Item 3 is one logit harder for group 1.
#' hard <- d$Item == 3 & d$group == 1
#' d$score[hard] <- rbinom(sum(hard), 1, plogis(qlogis(d$p[hard]) - 1))
#' fit <- fitIRT(d, pl = 2, cores = 1, verbose = 0)
#' sc <- scoreContributions(fit)
#' sc
#' ## Computed once, the contributions serve any number of tests.
#' scoreTest(sc, covariates = unique(d[c("id", "group")]), parameters = "B")
#' @export
scoreContributions <- function(fit, nodes = NULL, information = TRUE, cores = 1L,
  exclude = NULL){
  bigIRT_local_threads(cores)
  bigIRT_check_options()
  bigIRT_score_compute(fit, nodes = nodes, information = information, cores = cores,
    exclude = exclude, refit = length(exclude) > 0L)
}

## The work of scoreContributions(); `refit` re-estimates the ability side on
## the rows that are not held out.
bigIRT_score_compute <- function(fit, nodes = NULL, information = TRUE, cores = 1L,
  exclude = NULL, refit = FALSE, add_preds = NULL, adjust_method = "full"){
  item_labels <- rownames(fit$pars$B) %||% as.character(seq_len(fit$prepared$Nitems))
  ex <- NULL
  if(length(exclude)){
    ex <- match(as.character(exclude), item_labels)
    if(anyNA(ex)) stop("Unknown items in `exclude`: ", paste(exclude[is.na(ex)], collapse = ", "))
  }
  st <- bigIRT_score_setup(fit, cores = cores, exclude_items = ex, add_preds = add_preds)
  sdat <- st$sdat; K <- st$K; N <- st$N
  slots <- bigIRT_score_free_slots(sdat)
  rule <- bigIRT_score_rule(fit, K, nodes)
  method_used <- NA_character_
  if(isTRUE(refit) || length(add_preds)){
    stf <- if(!isTRUE(refit) && length(add_preds) && identical(adjust_method, "fast"))
      bigIRT_score_adjust_fast(st, rule, ncol(as.matrix(add_preds))) else NULL
    st <- stf %||% bigIRT_score_refit_ability(st, rule, est_sd = length(add_preds) > 0L)
    if(length(add_preds)) method_used <- if(is.null(stf)) "full" else "fast"
  }
  rc <- st$rc
  aq <- bigIRT_score_agq(st, rule, want_person = TRUE, row_out = if(isTRUE(information)) 2L else 1L,
    slot_out = as.integer(slots), row_hold = if(any(st$hold == 1L)) st$hold else integer(0))
  person_labels <- rownames(fit$pars$Ability) %||% as.character(seq_len(N))
  id_name <- names(fit$personPars)[1] %||% "id"
  item_name <- names(fit$itemPars)[1] %||% "Item"
  orig <- fit$pars$originalRow
  rows <- data.table::data.table(
    row = if(!is.null(orig)) as.integer(orig)[rc$rows] else rc$rows,
    id = person_labels[rc$ids], Item = item_labels[rc$items],
    person = as.integer(rc$ids), item = as.integer(rc$items),
    y = as.integer(sdat$score[rc$rows]))
  sm <- aq$row_scores
  for(jj in seq_along(slots)) data.table::set(rows, j = names(slots)[jj], value = sm[, jj])
  data.table::set(rows, j = "eta", value = sm[, length(slots) + 1L])
  data.table::set(rows, j = "ppred", value = sm[, length(slots) + 2L])
  ## Each response's derivative of its probability in a common shift of the
  ## person's ability, a (P - c)(d - P) / (d - c) at the predictive
  ## probability: what turns an expected-score change into an ability-
  ## equivalent one (scoreTest's effects).
  ## Without item predictors on the loadings or asymptotes these are the
  ## item's own, so one row per item suffices; computing them for every row
  ## would double the time of a purified screen on 20 million responses.
  if(all(c(sdat$NAitemPreds, sdat$NCitemPreds, sdat$NDitemPreds) == 0)){
    first <- !duplicated(rc$items)
    re <- bigIRT_laplace_row_effective(st$state, sdat, thetaBase = matrix(0, N, K), rows = rc$rows[first])
    map <- match(rc$items, rc$items[first])
    lo <- re$loadings[map, , drop = FALSE]; c_r <- re$c_row[map]; d_r <- re$d_row[map]
  } else {
    re <- bigIRT_laplace_row_effective(st$state, sdat, thetaBase = matrix(0, N, K),
      rows = rc$rows, context = rc)
    lo <- re$loadings; c_r <- re$c_row; d_r <- re$d_row
  }
  pp <- rows$ppred
  wq <- (pp - c_r) * (d_r - pp) / pmax(d_r - c_r, 1e-12)
  for(k in seq_len(K))
    data.table::set(rows, j = paste0("dpdtheta", if(K == 1L) "" else k), value = lo[, k] * wq)
  rm(re, lo, c_r, d_r, wq, pp)
  if(any(st$hold == 1L)) data.table::set(rows, j = "held", value = st$hold == 1L)
  if(isTRUE(information)){
    jj <- 0L
    for(b in seq_along(slots)) for(a in seq_len(b)){
      jj <- jj + 1L
      data.table::set(rows, j = paste0("I.", names(slots)[a], ".", names(slots)[b]),
        value = aq$row_info[, jj])
    }
  }
  ## Person side: the score in the ability mean and its information, from
  ## the same quadrature.
  pt <- bigIRT_score_person_terms(aq, st)
  dn <- if(K == 1L) "" else as.character(seq_len(K))
  persons <- data.table::data.table(id = person_labels, person = seq_len(N))
  for(k in seq_len(K)){
    data.table::set(persons, j = paste0("eap", dn[k]), value = pt$eap[, k])
    data.table::set(persons, j = paste0("sd", dn[k]), value = sqrt(pmax(pt$post_cov[k, k, ], 0)))
  }
  for(k in seq_len(K)) data.table::set(persons, j = paste0("mu", dn[k]), value = pt$score[, k])
  ## Each person's ability-regression prediction (the mean plus person-mean
  ## predictors times their coefficients) and total ability estimate (the
  ## base's posterior mean plus the same regression part).
  Pr <- as.integer(st$P_real %||% 0L)
  xb <- matrix(0, N, K)
  if(Pr > 0L){
    ## (The matrix itself when these are all its columns: a column subset
    ## would copy every predictor of every response.)
    Xr <- st$args$person_pred
    if(!is.matrix(Xr)) Xr <- as.matrix(Xr)
    if(ncol(Xr) != Pr) Xr <- Xr[, seq_len(Pr), drop = FALSE]
    smx <- rowsum(Xr, st$args$id, reorder = TRUE); ix <- as.integer(rownames(smx))
    Xbar <- matrix(0, N, Pr); Xbar[ix, ] <- smx / tabulate(st$args$id, N)[ix]
    xb <- Xbar %*% t(matrix(st$args$Abilitybeta[, seq_len(Pr)], K, Pr))
  }
  for(k in seq_len(K)){
    data.table::set(persons, j = paste0("pred", dn[k]), value = st$args$prior_mean[, k] + xb[, k])
    data.table::set(persons, j = paste0("ability", dn[k]), value = pt$eap[, k] + xb[, k])
  }
  jj <- 0L
  for(l in seq_len(K)) for(k in seq_len(l)){
    jj <- jj + 1L
    data.table::set(persons, j = paste0("Imu.", k, ".", l), value = pt$info[, jj])
  }
  structure(list(rows = rows, persons = persons, slots = slots, K = K,
    rule = paste(unique(rule$desc), collapse = ","),
    item_free = bigIRT_score_item_free(sdat, slots),
    item_labels = item_labels, person_labels = person_labels,
    id_name = id_name, item_name = item_name,
    n_input_rows = length(fit$pars$p %||% numeric(0)),
    person_preds = if(isTRUE(sdat$NpersonPreds > 0)) colnames(as.matrix(fit$pars$Abilitybeta)) %||% character(0) else character(0),
    person_pred_means = if(isTRUE(sdat$NpersonPreds > 0)) bigIRT_laplace_person_means_by_id(sdat) else NULL,
    ## Which coefficients the fit shares across dimensions or holds at zero
    ## (abilityBetaMap; NULL when each is free), for the ability tests' nuisance.
    ability_beta_map = if(isTRUE(sdat$NpersonPreds > 0) && !bigIRT_beta_identity(fit$prepared))
      bigIRT_beta_map(fit$prepared) else NULL,
    excluded = if(length(ex)) item_labels[ex] else character(0),
    ability_beta = { ab <- st$args$Abilitybeta[, seq_len(st$P_real), drop = FALSE]
      colnames(ab) <- st$pred_names; ab },
    ability_mean = st$args$prior_mean[1, ],
    ability_sd = st$ability_sd %||% sqrt(diag(solve(matrix(if(length(dim(st$prior_prec)) == 3L)
      st$prior_prec[, , 1] else st$prior_prec, K, K)))),
    adjusted = colnames(add_preds) %||% character(0),
    refit_iter = st$refit_iter %||% NA_integer_, refit_converged = st$refit_converged %||% NA,
    adjust_method = method_used,
    value = aq$value, nodes = nodes, fit_key = bigIRT_score_fit_key(fit)),
    class = "bigIRT_scores")
}

## A fingerprint of the estimates a fit's score contributions depend on, so
## contributions passed back to scoreTest() can be checked against the fit.
bigIRT_score_fit_key <- function(fit){
  x <- unlist(lapply(c("A", "B", "C", "D", "Abilitybeta"), function(n) as.numeric(fit$pars[[n]])))
  x <- x[is.finite(x)]
  c(length(x), sum(x), sum(x * seq_along(x)), length(fit$pars$p %||% numeric(0)))
}

bigIRT_score_check_contributions <- function(sc, fit, nodes){
  if(!inherits(sc, "bigIRT_scores")) stop("`contributions` must come from scoreContributions().")
  if(length(sc$excluded) || length(sc$adjusted))
    stop("`contributions` must be computed without `exclude` or added predictors.")
  if(!identical(sc$nodes, nodes))
    stop("`contributions` were computed with different `nodes`.")
  if(is.null(sc$fit_key) || !isTRUE(all.equal(sc$fit_key, bigIRT_score_fit_key(fit), tolerance = 1e-12)))
    stop("`contributions` do not belong to this fit.")
  invisible(TRUE)
}

#' @export
print.bigIRT_scores <- function(x, ...){
  cat(sprintf("Score contributions: %d responses, %d persons, slots %s, rule %s\n",
    nrow(x$rows), nrow(x$persons), paste(names(x$slots), collapse = ", "), x$rule))
  tot <- x$rows[, lapply(.SD, function(v) sum(v)), .SDcols = names(x$slots)]
  cat("Summed over all responses (near zero at a fitted optimum, up to the item prior):\n")
  print(tot)
  invisible(x)
}

#' Score contributions as an estimating-function matrix
#'
#' Arranges the score contributions of [scoreContributions()] as the matrix
#' [sandwich::estfun()] returns: one row per person (the person's marginal
#' score, summed over their responses) or per response, one column per free
#' item parameter. Tools built on `estfun`, such as the generalised
#' fluctuation tests of `strucchange::gefp()` and `strucchange::sctest()`,
#' then run on a bigIRT fit as they do on `mirt` fits.
#'
#' Persons are independent and are the units such tools assume; responses
#' within a person are not, so `level = "row"` is for bookkeeping (a
#' covariate given per response), not for tests that treat rows as
#' independent -- [scoreTest()] handles those. Those tools decorrelate with
#' the outer product of these scores; [scoreTest()] uses each response's
#' expected information instead, which on thin items is better calibrated.
#'
#' @param x A `bigIRT_scores` object.
#' @param items Items to include, by label, as in the first column of
#'   `fit$itemPars` (default all). Each free parameter is a column, so for
#'   large banks choose items.
#' @param parameters Parameter types to include: any of `"B"`, `"A"` (all
#'   loadings), `"C"`, `"D"`.
#' @param level `"person"` (default) or `"row"`.
#' @param ... Unused.
#' @return A matrix with rows in the order of `x$persons` (or `x$rows`) and
#'   columns named `item:parameter`.
#' @examples
#' if (requireNamespace("sandwich", quietly = TRUE)) {
#' set.seed(1)
#' sim <- simIRT(Nsubs = 300, Nitems = 15, NitemsAnswered = 15, ASD = .2, BSD = 1,
#'   logitCMean = -20, logitCSD = 0)
#' fit <- fitIRT(sim$dat, pl = 2, cores = 1, verbose = 0)
#' sc <- scoreContributions(fit)
#' ## Each person's score for item 3's intercept and loading. A fluctuation
#' ## test orders these by a covariate, e.g. with strucchange::gefp(sc,
#' ## fit = NULL, order.by = z, scores = function(x) sandwich::estfun(x,
#' ## items = "3")).
#' S <- sandwich::estfun(sc, items = "3")
#' head(S)
#' colSums(S)  # near zero at the fitted optimum, up to the item prior
#' }
#' @rawNamespace S3method(sandwich::estfun, bigIRT_scores)
estfun.bigIRT_scores <- function(x, items = NULL, parameters = c("B", "A", "C", "D"),
  level = c("person", "row"), ...){
  level <- match.arg(level)
  R <- x$rows; slots <- names(x$slots)
  pmap <- list(B = "B", A = grep("^A[0-9]*$", slots, value = TRUE), C = "C", D = "D")
  use <- intersect(unlist(pmap[intersect(parameters, names(pmap))], use.names = FALSE), slots)
  ii <- if(is.null(items)) seq_along(x$item_labels) else match(as.character(items), x$item_labels)
  if(anyNA(ii)) stop("Unknown items: ", paste(items[is.na(ii)], collapse = ", "))
  free <- x$item_free[ii, use, drop = FALSE]
  if(!any(free)) stop("No free parameters of those types for those items.")
  if(sum(free) > 2000L && is.null(items))
    stop(sum(free), " columns; choose `items`.")
  col_of <- matrix(0L, length(x$item_labels), length(use), dimnames = list(NULL, use))
  col_of[ii, ][free] <- seq_len(sum(free))
  keep <- R$item %in% ii
  Rk <- R[keep]
  M <- matrix(0, nrow(Rk), sum(free))
  for(s in use){
    cc <- col_of[Rk$item, s]
    ok <- cc > 0L
    M[cbind(which(ok), cc[ok])] <- Rk[[s]][ok]
  }
  wh <- which(col_of > 0L, arr.ind = TRUE)
  colnames(M)[col_of[wh]] <- paste0(x$item_labels[wh[, 1]], ":", use[wh[, 2]])
  if(level == "row"){
    out <- matrix(0, nrow(R), ncol(M), dimnames = list(NULL, colnames(M)))
    out[keep, ] <- M
    return(out)
  }
  out <- matrix(0, nrow(x$persons), ncol(M), dimnames = list(x$person_labels, colnames(M)))
  sm <- rowsum(M, Rk$person, reorder = TRUE)
  out[as.integer(rownames(sm)), ] <- sm
  out
}
