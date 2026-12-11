## Post-fit inference for Laplace fits: item information and standard errors,
## block-resolved convergence, information criteria, held-out scoring, and
## PSIS-LOO.
##
## The pieces here all come off one object. The Laplace objective's curvature in
## the item block is the observed information, which the empirical-Bayes M-step
## also builds per item. It gives item standard errors, an effective parameter
## count for penalised fits, and a scale-free convergence measure.

## Rebuild the direct-Laplace evaluation context from a fitted object and
## evaluate once at the fitted parameters. Inputs: a fit carrying internals.
## Returns the evaluation, context, layout, standata and state. Mutates nothing.
bigIRT_direct_eval_from_fit <- function(fit, keep_covariance = TRUE, cores = 1L, jitter = 1e-6){
  if(is.null(fit$internals) || is.null(fit$internals$sdat))
    stop("This needs the prepared data. Refit with `keepInternals = TRUE`.")
  sdat <- fit$internals$sdat
  state <- fit$internals$state
  map <- identical(fit$backend, "map")
  ecorr <- isTRUE(fit$laplaceStatus$estimated_corr)
  ## A fit refined by quadrature is at the optimum of the quadrature objective,
  ## not of Laplace, and a joint-MAP fit at the joint mode; anything differenced
  ## around a fit must use the objective it ended on.
  rule <- if(identical(fit$laplaceStatus$marginal, "agq"))
    bigIRT_agq_rules(sdat$Nscales, nodes = fit$laplaceStatus$agq_rule$nodes,
      points = fit$laplaceStatus$agq_rule$points, inflate = fit$laplaceStatus$agq_rule$inflate,
      pairs = isTRUE(fit$laplaceStatus$agq_rule$pairs),
      nodes3 = fit$laplaceStatus$agq_rule$nodes3 %||% 0L) else NULL
  built <- bigIRT_laplace_context(sdat, state, estimateAbilityCorr = ecorr, cores = cores,
    map = map, agq = rule, laplace2 = identical(fit$laplaceStatus$marginal, "laplace2"))
  ctx <- built$context; state <- built$state; layout <- built$layout
  par <- bigIRT_laplace_pack_direct_state(state, sdat, layout = layout)
  ev <- bigIRT_laplace_direct_objective(
    par = par, state = state, sdat = sdat,
    prior_precision = fit$internals$priorPrecision,
    theta_init = fit$internals$thetaBase, jitter = jitter,
    keep_covariance = keep_covariance, context = ctx)
  list(eval = ev, context = ctx, layout = layout, sdat = sdat, state = ev$state, par = par)
}

## Per-item observed information blocks for the free item parameters.
##
## This is the same construction the empirical-Bayes M-step uses, with two
## restrictions lifted. That code skips any block with fewer than three free
## parameters, because a hyperparameter needs a dispersion to estimate; a
## standard error does not, so the restriction does not apply here. It also
## skips discrimination beyond one dimension. Lifting that one needs the
## dimension-aware derivative written out below, because the obvious reading of
## `A_ref` is its first column, which silently zeroes every item that loads on a
## later dimension and sends its standard error to the prior.
##
## Returns a P x P x Nitems array of likelihood information, the matching prior
## precision, and the block labels. Mutates nothing.
## Chain-rule factors of the asymptote links, written in terms of the link's
## value: c = plogis(x)/2 gives dc/dx = c(1 - 2c); d = plogis(x)/2 + 1/2 gives
## dd/dx = (2d - 1)(1 - d). Using the plain-logistic c(1 - c) and d(1 - d)
## instead overstates their information by (1-c)^2/(1-2c)^2 and d^2/(2d-1)^2.
bigIRT_dc_dx <- function(c) c * (1 - 2 * c)
bigIRT_dd_dx <- function(d) (2 * d - 1) * (1 - d)

## Per-row ability, base ability plus the person-covariate term, as the
## likelihood uses it. Taken from `row_effective` when it carries it (the R
## builder does, the kernel's does not). Returns an Nobs x K matrix.
bigIRT_row_ability <- function(state, sdat, row_context, thetaBase, row_effective = NULL){
  K <- as.integer(sdat$Nscales)
  if(!is.null(row_effective$row_ability))
    return(matrix(as.numeric(row_effective$row_ability), ncol = K))
  th <- matrix(as.numeric(thetaBase), ncol = K)
  rab <- th[as.integer(row_context$ids), , drop = FALSE]
  if(isTRUE(sdat$NpersonPreds > 0) && length(state$Abilitybeta))
    rab <- rab + row_context$person_pred %*% t(state$Abilitybeta)
  fx <- row_context$fixed_ability
  if(!is.null(fx) && any(fx)) rab[fx] <- row_context$fixed_ability_value[fx]
  rab
}

## Which free parameter each item holds in each per-item block.
##
## A per-item block describes one parameter type with one parameter per item.
## Free parameters are stored in item order and an anchored item has none, so
## item j holds free index j only while no item has that type fixed. The
## pairing is therefore read from the fixed flags and the free-index maps (cf.
## the grouping in bigIRT_laplace_hyper_pieces), and one difficulty anchored
## through itemDat leaves every other item's difficulty in the B block.
##
## Returns a P x Nitems integer matrix, one row per block in B, A, C, D order:
## item j's position in that block's free vector (state$Bpars, ...; its
## optimiser coordinate is layout[[b]][pos]), NA where item j has it fixed. A
## block is present when any item has it free -- discrimination only while no
## item has more than one free loading, since free cross-loadings are not one
## parameter per item. `active` picks rows instead, NA throughout for a block
## this rule does not describe.
bigIRT_item_free_pos <- function(sdat, active = NULL){
  ni <- as.integer(sdat$Nitems); K <- as.integer(sdat$Nscales)
  pos <- function(fixed, ref){
    p <- as.integer(ref); p[as.integer(fixed) == 1L] <- NA_integer_; p
  }
  ## fixedAlog and freeAref run item-major over the (item, scale) cells.
  pA <- matrix(pos(sdat$fixedAlog, sdat$freeAref), ni, K, byrow = TRUE)
  nA <- rowSums(!is.na(pA))
  A <- rep(NA_integer_, ni)
  if(all(nA <= 1L)){
    pA[is.na(pA)] <- 0L
    A <- as.integer(rowSums(pA)); A[nA == 0L] <- NA_integer_
  }
  fp <- rbind(B = pos(sdat$fixedB, sdat$freeBref), A = A,
              C = pos(sdat$fixedClogit, sdat$freeCref),
              D = pos(sdat$fixedDlogit, sdat$freeDref))
  if(is.null(active)) active <- rownames(fp)[rowSums(!is.na(fp)) > 0L]
  out <- fp[match(active, rownames(fp)), , drop = FALSE]
  rownames(out) <- active
  out
}

## Optimiser coordinates of item j's parameters in `active` blocks, NA where
## the item has one fixed. `fp` is bigIRT_item_free_pos() over `active`.
bigIRT_item_coords <- function(fp, layout, j){
  vapply(rownames(fp), function(b) layout[[b]][fp[b, j]], integer(1))
}

## Optimiser coordinates of item j's own covariate coefficients
## (itemSpecificBetas), in the order the kernels' item blocks hold them after
## the slots (src/bigirt_item_blocks.h): the B covariates, the A covariates for
## each dimension in turn, then C and D. NA where the item has that parameter
## fixed, and throughout when coefficients are shared across items: a shared
## coefficient belongs to no item's block.
bigIRT_item_beta_coords <- function(sdat, layout, j){
  K <- as.integer(sdat$Nscales)
  own <- identical(as.integer(sdat$itemSpecificBetas)[1], 1L)
  one <- function(lay, npred, fixed, ref){
    npred <- as.integer(npred)
    if(npred == 0L) return(integer(0))
    if(!own || !length(lay) || as.integer(fixed) == 1L || as.integer(ref) <= 0L)
      return(rep(NA_integer_, npred))
    ## Coefficients are rows (one per free parameter) by covariates, packed
    ## column major; an item's row is its free parameter's index.
    as.integer(lay[(seq_len(npred) - 1L) * (length(lay) %/% npred) + as.integer(ref)])
  }
  cell <- (j - 1L) * K + seq_len(K)
  c(one(layout$B_beta, sdat$NBitemPreds, sdat$fixedB[j], sdat$freeBref[j]),
    unlist(lapply(seq_len(K), function(k) one(layout$A_beta, sdat$NAitemPreds,
      sdat$fixedAlog[cell[k]], sdat$freeAref[cell[k]]))),
    one(layout$C_beta, sdat$NCitemPreds, sdat$fixedClogit[j], sdat$freeCref[j]),
    one(layout$D_beta, sdat$NDitemPreds, sdat$fixedDlogit[j], sdat$freeDref[j]))
}

bigIRT_item_info_blocks <- function(state, sdat, context, row_effective, posterior, thetaBase){
  if(is.null(posterior$covariance))
    stop("Item information needs the person posterior covariances.")
  K <- as.integer(sdat$Nscales); ni <- as.integer(sdat$Nitems)
  ids <- as.integer(context$row_context$ids)
  eta <- as.numeric(row_effective$eta_row)
  cr <- as.numeric(row_effective$c_row); dr <- as.numeric(row_effective$d_row)
  gg <- inv_logit(eta); qq <- gg * (1 - gg); u <- dr - cr
  p <- pmin(pmax(cr + u * gg, 1e-12), 1 - 1e-12)
  s <- u * qq
  r <- pmax(p * (1 - p), 1e-12)

  lo <- row_effective$loadings
  if(is.null(dim(lo))) lo <- matrix(lo, ncol = K)
  Sig <- posterior$covariance
  ## One pass rather than K^2 passes over the response set.
  aSa <- .Call(`_bigIRT_row_aSa_cpp_impl`, ids, lo, as.numeric(Sig),
               as.integer(sdat$Nsubs), K)
  ## The Laplace correction: information in an item parameter net of what the
  ## person's own uncertainty already absorbs. Without it these are conditional
  ## (JML-like) standard errors and are too small.
  wcorr <- pmax(1 / r - (s^2 * aSa) / r^2, 0)

  th <- if(K == 1L) matrix(as.numeric(thetaBase), ncol = 1L) else as.matrix(thetaBase)
  ## Discrimination multiplies the ROW ability, which carries the person
  ## covariate term x_row'beta on top of the base ability. The kernel's
  ## row_effective does not return it, so rebuild it when absent.
  rab <- bigIRT_row_ability(state, sdat, context$row_context, th, row_effective)
  invspA <- as.numeric(state$invspApars)

  ## Discrimination enters through the loading, and `A_ref` carries one
  ## parameter index per (row, latent dimension). Reading only its first column
  ## (enough for the empirical-Bayes path, which drops this block beyond one
  ## dimension) would leave every item loading on a later dimension with no
  ## likelihood information, and its standard error at the prior. So sum over
  ## the dimensions:
  ##   d eta_r / d invspA_q = sigmoid(invspA_q) * sum_k [A_ref[r,k]==q] *
  ##                          (loading_rk / A_q) * theta_ik,
  ## where the loading-to-A ratio carries any fixed pattern multiplying A_q, and
  ## the whole thing collapses to sigmoid * theta in the one-dimensional case.
  A_ref <- context$A_ref
  if(is.null(dim(A_ref))) A_ref <- matrix(as.integer(A_ref), ncol = 1L)
  qrow <- integer(length(ids)); contrib <- numeric(length(ids))
  if(length(invspA)){
    sig <- inv_logit(invspA)
    Aval <- pmax(afunc(invspA), 1e-12)
    ## A signed loading (signedLoadings) is invspA_q itself, plus any covariate
    ## term: slope one and no ratio to carry, so its derivative is theta alone.
    signedA <- bigIRT_laplace_signed_A(sdat) == 1L
    if(any(signedA)) sig[signedA] <- 1
    for(k in seq_len(ncol(A_ref))){
      hit <- A_ref[, k] > 0L & A_ref[, k] <= length(invspA)
      if(!any(hit)) next
      q <- A_ref[hit, k]
      qrow[hit] <- q
      ratio <- lo[hit, k] / Aval[q]
      if(any(signedA)) ratio[signedA[q]] <- 1
      contrib[hit] <- contrib[hit] + ratio * rab[hit, k]
    }
  }
  V_A <- numeric(length(ids))
  ok <- qrow > 0L
  if(any(ok)) V_A[ok] <- s[ok] * sig[qrow[ok]] * contrib[ok]

  ## Every entry is dp/dparameter, so information is V V' / (p(1-p)). The
  ## asymptotes are c = plogis(x)/2 and d = plogis(x)/2 + 1/2 (cfunc, dfunc),
  ## so their chain-rule factors are those of bigIRT_dc_dx and bigIRT_dd_dx,
  ## as in the kernel's gradient -- not the plain-logistic c(1-c) and d(1-d).
  V <- list(B = -s, A = V_A,
            C = (1 - gg) * bigIRT_dc_dx(cr), D = gg * bigIRT_dd_dx(dr))
  est <- list(B = as.numeric(state$Bpars), A = invspA,
              C = as.numeric(state$logitCpars), D = as.numeric(state$logitDpars))
  ## A block for each parameter type some item has free, one parameter per
  ## item (bigIRT_item_free_pos); free multidimensional loadings are a
  ## different parameterisation that this construction does not describe.
  free_pos <- bigIRT_item_free_pos(sdat)
  active <- rownames(free_pos)
  if(!length(active)) return(NULL)
  V <- V[active]; est <- est[active]; P <- length(active)

  ## All P(P+1)/2 pairs gathered by item in one pass, rather than a rowsum over
  ## every response for each pair. Gathered by ITEM, not by B_ref: the
  ## free-difficulty index is the item only while every difficulty is free,
  ## and an anchored item's rows carry index 0 there. A parameter an item has
  ## fixed is not estimated, so its V is zeroed on that item's rows and its
  ## entries are NA, as in bigIRT_laplace_hyper_pieces: each item's block is
  ## over its free parameters, and the item's other parameters sit at their
  ## fixed values.
  item <- as.integer(context$items)
  for(b in active){
    off <- is.na(free_pos[b, item])
    if(any(off)) V[[b]][off] <- 0
  }
  S <- .Call(`_bigIRT_item_info_accum_cpp_impl`, item,
             matrix(unlist(V, use.names = FALSE), ncol = P), wcorr, ni)
  dimnames(S) <- list(active, active, NULL)

  prior_sd <- bigIRT_block_field("sd")
  prec <- matrix(0, nrow = P, ncol = ni, dimnames = list(active, NULL))
  if(isTRUE(as.logical(sdat$dopriors))){
    for(b in active){
      sd_b <- as.numeric(sdat[[prior_sd[[b]]]])
      if(!length(sd_b)) next
      prec[b, ] <- 1 / rep_len(pmax(sd_b, 1e-8), ni)^2
    }
  }
  fixed <- is.na(free_pos)
  if(any(fixed)){
    prec[fixed] <- NA_real_
    for(j in which(colSums(fixed) > 0L)){
      S[fixed[, j], , j] <- NA_real_
      S[, fixed[, j], j] <- NA_real_
    }
  }
  list(info = S, prior_precision = prec, active = active, P = P, ni = ni, est = est,
       free_pos = free_pos)
}

## Item information, standard errors and effective parameter count.
##
## With `priors = TRUE` the fit is penalised and the standard errors describe
## posterior curvature, not repeated sampling.
##
## Two methods, and the difference between them has been measured rather than
## assumed. On a 40-item, 1200-person two-parameter fit, checked against the
## full numerical Hessian with the person modes re-solved to 1e-8:
##
##   "profile"  the empirical-Bayes profile weight, in closed form and free.
##              Standard errors run about 6 per cent small at the median and
##              17 per cent small at worst. Two things cause that: the profile
##              weight is not quite the objective's curvature, and the
##              block-diagonal form drops item-item covariance through shared
##              persons. Splitting them, block-diagonality alone is worth only
##              1 per cent at the median and 5.8 per cent at worst, so most of
##              the gap is the weight, not the block structure.
##
##   "hessian"  central differences of the analytic gradient, per item block.
##              Exact up to that same 1 per cent block-diagonal term. Costs
##              2 x P objective evaluations per item, so it is for checking a
##              fit or for small problems, not for a hundred thousand items.
##
## The person modes must be re-solved at each perturbed point or the result is
## the frozen-mode curvature instead, which is a different and larger quantity.
## That is what `person_tol` is for, and its default here is far tighter than
## the one used during fitting.
#' Item information and standard errors
#'
#' The information about each item's free parameters, with the standard errors
#' and the effective number of parameters that follow from it. With priors (the
#' default) the fit is penalised, so these describe the curvature of the
#' posterior.
#'
#' @param fit A fit from [fitIRT()]. Unless the fit's convergence certificate
#'   stored the covariance (the default), it needs `keepInternals = TRUE`.
#' @param cores Number of threads.
#' @param method `"auto"` uses `"exact"` when the convergence certificate
#'   stored it, otherwise `"hessian"` if that fits in `time_budget`, otherwise
#'   `"profile"`.
#'   `"exact"`: each item's block of the inverse of the full Hessian of the
#'   fitted objective, so each standard error allows for every other parameter
#'   being estimated too.
#'   `"hessian"`: differences the gradient for each item and inverts that
#'   item's block alone, holding everything else at its estimate.
#'   `"profile"`: a closed-form approximation that costs almost nothing, but
#'   its standard errors are about 6 per cent too small.
#' @param person_tol Tolerance for the person modes under `"hessian"`. It must
#'   be much tighter than in fitting, or the differences measure the wrong
#'   curvature.
#' @param eps Step size of the differences.
#' @param max_blocks `"hessian"` refuses fits with more items than this.
#' @param time_budget Seconds `"auto"` may spend on `"hessian"`.
#' @return An object of class `bigIRT_iteminfo`, a list. P is the number of
#'   parameter types free on at least one item; for an item with a parameter
#'   fixed (through `itemDat`), that parameter is `NA`.
#' \describe{
#'   \item{`information`}{P x P x items array of likelihood information (for
#'     `"exact"`, the inverse of each item's covariance block, prior included).}
#'   \item{`prior_precision`}{The matching prior precision.}
#'   \item{`covariance`}{The inverse of each block.}
#'   \item{`se`}{Items x P matrix of standard errors.}
#'   \item{`edf`}{Effective number of parameters, per item and in total.}
#'   \item{`free`}{Items x P logical matrix, `TRUE` where the item has that
#'     parameter free.}
#'   \item{`se_loadings`}{For `"exact"` with signed loadings (`signedLoadings`
#'     in [fitIRT()]): items x dimensions standard errors of every free
#'     loading.}
#' }
#' @seealso [tidyIRT()] for standard errors on the reported scale,
#'   [vcov.bigIRT_fit()].
#' @examples
#' set.seed(1)
#' sim <- simIRT(Nsubs = 300, Nitems = 15, NitemsAnswered = 15, ASD = .2, BSD = 1,
#'   logitCMean = -20, logitCSD = 0)
#' fit <- fitIRT(sim$dat, pl = 2, cores = 1)
#' info <- itemInformation(fit)
#' info
#' head(info$se)
#' @export
itemInformation <- function(fit, cores = 1L, method = c("auto", "exact", "profile", "hessian"),
                            person_tol = 1e-8, eps = 1e-4, max_blocks = 2000L,
                            time_budget = 60){
  bigIRT_local_threads(cores)
  ## Information and standard errors are computed in the optimiser's metric,
  ## from the fit's state. normalise = TRUE moves the reported parameters onto
  ## another metric afterwards, so the errors would describe parameters the
  ## fit no longer reports.
  if(isTRUE(fit$normalised))
    stop("Standard errors are not available for a fit with normalise = TRUE: they would ",
      "describe the unnormalised parameters. Refit with normalise = FALSE, and normalise ",
      "afterwards with normaliseIRT(fit) if a fixed metric is wanted.",
      call. = FALSE)
  bigIRT_item_information(fit, cores = cores, method = match.arg(method),
    person_tol = person_tol, eps = eps, max_blocks = max_blocks, time_budget = time_budget)
}

## The computation behind itemInformation(), without the normalise guard: the
## package's own callers (effective degrees of freedom, convergence checks,
## covariate errors) want quantities that do not depend on the reported metric.
bigIRT_item_information <- function(fit, cores = 1L, method = c("auto", "exact", "profile", "hessian"),
                            person_tol = 1e-8, eps = 1e-4, max_blocks = 2000L,
                            time_budget = 60){
  method <- match.arg(method)
  ## The full inverse of the exact Hessian (R/certify.R), free when the fit's
  ## certificate kept it.
  if(identical(method, "exact") || (identical(method, "auto") &&
     !is.null(fit$laplaceStatus$certificate$covariance$items)))
    return(bigIRT_iteminfo_exact(fit, cores = cores))
  t0 <- as.numeric(proc.time()[["elapsed"]])
  d <- bigIRT_direct_eval_from_fit(fit, keep_covariance = TRUE, cores = cores)
  eval_sec <- max(as.numeric(proc.time()[["elapsed"]]) - t0, 1e-4)
  re <- bigIRT_laplace_row_effective(
    state = d$state, sdat = d$sdat, thetaBase = d$eval$posterior$theta_mode,
    rows = d$context$train_rows, context = d$context$row_context)
  blocks <- bigIRT_item_info_blocks(
    state = d$state, sdat = d$sdat, context = d$context, row_effective = re,
    posterior = d$eval$posterior, thetaBase = d$eval$posterior$theta_mode)
  if(is.null(blocks)) stop("No per-item free parameter blocks were found in this fit.")
  P <- blocks$P; ni <- blocks$ni; active <- blocks$active
  if(identical(method, "auto")){
    ## The differenced method is the accurate one, so take it whenever it fits
    ## in the budget. Cost is two evaluations per item parameter, and one
    ## evaluation has just been timed above.
    projected <- 2 * P * ni * eval_sec
    method <- if(projected <= time_budget && ni <= max_blocks) "hessian" else "profile"
    if(identical(method, "profile"))
      message(sprintf(paste0("itemInformation: exact differencing would need about %.0f s ",
        "(%d evaluations); using the closed-form weight, whose standard errors run ",
        "about 6%% small. Pass method = \"hessian\" to insist, or raise time_budget."),
        projected, 2L * P * ni))
  }
  if(identical(method, "hessian")){
    if(ni > max_blocks)
      stop(sprintf(paste0("method = \"hessian\" needs %d objective evaluations for %d items. ",
        "Raise `max_blocks` to insist, or use method = \"profile\"."), 2L * P * ni, ni))
    blocks$info <- bigIRT_item_hessian_blocks(d, fit, blocks, person_tol = person_tol, eps = eps)
    ## The differenced curvature already carries the prior, so do not add it twice.
    blocks$prior_precision[!is.na(blocks$prior_precision)] <- 0
  }
  se <- matrix(NA_real_, nrow = ni, ncol = P, dimnames = list(NULL, active))
  edf <- matrix(NA_real_, nrow = ni, ncol = P, dimnames = list(NULL, active))
  cov_arr <- array(NA_real_, c(P, P, ni), dimnames = list(active, active, NULL))
  ## Each item's block over the parameters it has free; one it has fixed keeps
  ## NA, and is held at its value rather than integrated over.
  free <- !is.na(blocks$free_pos)
  for(j in seq_len(ni)){
    f <- free[, j]
    if(!any(f)) next
    Sj <- matrix(blocks$info[, , j], P, P)[f, f, drop = FALSE]
    Hj <- Sj + diag(blocks$prior_precision[f, j], sum(f))
    Vj <- try(solve(Hj), silent = TRUE)
    if(inherits(Vj, "try-error")) next
    cov_arr[f, f, j] <- Vj
    dv <- diag(Vj)
    se[j, f] <- sqrt(pmax(dv, 0))
    ## Effective parameters: how much of each block the data, rather than the
    ## prior, is responsible for. Equals P when the prior is flat.
    edf[j, f] <- pmax(pmin(diag(Sj %*% Vj), 1), 0)
  }
  structure(list(
    information = blocks$info, prior_precision = blocks$prior_precision,
    covariance = cov_arr, se = se, edf = edf, active = active,
    method = method,
    penalised = isTRUE(as.logical(d$sdat$dopriors)),
    n_items = ni, edf_total = sum(edf, na.rm = TRUE),
    free = matrix(t(free), ni, P, dimnames = list(NULL, active))
  ), class = "bigIRT_iteminfo")
}

## Per-item curvature by central differences of the analytic gradient, with the
## person modes re-solved at every perturbed point.  Returns the same
## P x P x Nitems array shape as the closed-form construction, NA where the
## item has the parameter fixed.
bigIRT_item_hessian_blocks <- function(d, fit, blocks, person_tol = 1e-8, eps = 1e-4){
  lay <- d$layout; P <- blocks$P; ni <- blocks$ni; active <- blocks$active
  gf <- function(p) bigIRT_laplace_direct_objective(par = p, state = d$state,
    sdat = d$sdat, prior_precision = fit$internals$priorPrecision,
    theta_init = d$eval$posterior$theta_mode, keep_covariance = TRUE,
    context = d$context, tol = person_tol, max_iter = 200L)$approx_grad
  out <- array(0, c(P, P, ni), dimnames = list(active, active, NULL))
  ## Item j's coordinate in each block, through its free position: index j
  ## is item j only while no item has that parameter fixed.
  cj <- vapply(seq_len(ni), function(j) bigIRT_item_coords(blocks$free_pos, lay, j), integer(P))
  cj <- matrix(cj, P, ni)
  for(a in seq_len(P)){
    for(j in seq_len(ni)){
      if(is.na(cj[a, j])) next
      pu <- d$par; pu[cj[a, j]] <- pu[cj[a, j]] + eps
      pl <- d$par; pl[cj[a, j]] <- pl[cj[a, j]] - eps
      col <- (gf(pu) - gf(pl)) / (2 * eps)
      for(b in seq_len(P)) if(!is.na(cj[b, j])) out[b, a, j] <- -col[cj[b, j]]
    }
  }
  for(j in seq_len(ni)){
    M <- matrix(out[, , j], P, P)
    out[, , j] <- 0.5 * (M + t(M))
    fx <- is.na(cj[, j])
    if(any(fx)){ out[fx, , j] <- NA_real_; out[, fx, j] <- NA_real_ }
  }
  out
}

#' @export
print.bigIRT_iteminfo <- function(x, ...){
  cat(sprintf("bigIRT item information: %d items, blocks [%s]\n", x$n_items,
    paste(x$active, collapse = ", ")))
  cat(sprintf("Standard errors are %s, by the %s method%s.\n",
    if(isTRUE(x$penalised)) "posterior (the fit is penalised by priors)" else "likelihood-based",
    if(is.null(x$method)) "profile" else x$method,
    switch(if(is.null(x$method)) "profile" else x$method,
      profile = " (about 6% small; see ?itemInformation)",
      exact = " (the inverse of the convergence certificate's curvature)", "")))
  cat(sprintf("Effective parameters: %.1f of %d\n", x$edf_total,
    if(!is.null(x$free)) sum(x$free) else x$n_items * length(x$active)))
  print(summary(as.data.frame(x$se)))
  invisible(x)
}

## Standard errors for the ability covariate coefficients.
##
## The block is tiny -- a handful of coefficients -- so its curvature is taken
## by central differences of the analytic gradient rather than derived. That
## costs two objective evaluations per coefficient and needs no new mathematics.
##
## Inverting that block alone would answer the wrong question. It gives the
## variance of the coefficient with every item parameter held at its estimate,
## and against a simulation the resulting standard errors ran about 20 per cent
## small, with z scores spread 1.23 rather than 1. What is wanted is the
## marginal variance, allowing the item parameters to be uncertain too, which is
## the Schur complement
##   V_bb = ( H_bb - H_bp H_pp^-1 H_pb )^-1.
## The cross term H_bp falls out of the same difference quotients, and H_pp is
## block-diagonal by item, so the correction costs nothing extra.
bigIRT_covariate_vcov <- function(fit, eps = 1e-4, cores = 1L, person_tol = 1e-8,
                                  marginal = TRUE){
  d <- bigIRT_direct_eval_from_fit(fit, keep_covariance = TRUE, cores = cores)
  idx <- d$layout$ability_beta
  if(!length(idx)) return(NULL)
  g <- function(par){
    ev <- bigIRT_laplace_direct_objective(
      par = par, state = d$state, sdat = d$sdat,
      prior_precision = fit$internals$priorPrecision,
      theta_init = d$eval$posterior$theta_mode,
      keep_covariance = TRUE, context = d$context,
      ## Without a tight person tolerance the modes do not move under a small
      ## perturbation and this returns frozen-mode curvature, a larger and
      ## different quantity.
      tol = person_tol, max_iter = 200L)
    ev$approx_grad
  }
  n <- length(idx)
  cols <- matrix(NA_real_, length(d$par), n)
  for(i in seq_len(n)){
    pu <- d$par; pu[idx[i]] <- pu[idx[i]] + eps
    pl <- d$par; pl[idx[i]] <- pl[idx[i]] - eps
    cols[, i] <- (g(pu) - g(pl)) / (2 * eps)
  }
  ## The objective is a log density, so its curvature is the negative Hessian.
  Hbb <- -cols[idx, , drop = FALSE]
  Hbb <- 0.5 * (Hbb + t(Hbb))
  prec <- Hbb
  if(isTRUE(marginal)){
    ii <- try(bigIRT_item_information(fit, cores = cores, method = "profile"), silent = TRUE)
    if(!inherits(ii, "try-error")){
      P <- length(ii$active); ni <- ii$n_items
      ## Over each item's free parameters, found through its free position, so
      ## an item with an anchored difficulty still enters the correction
      ## through its free ones; that matters wherever a covariate is not
      ## centred.
      fp <- bigIRT_item_free_pos(d$sdat, ii$active)
      for(j in seq_len(ni)){
        f <- !is.na(fp[, j])
        if(!any(f)) next
        rows <- bigIRT_item_coords(fp, d$layout, j)[f]
        if(anyNA(rows)) next
        Vj <- matrix(ii$covariance[, , j], P, P)[f, f, drop = FALSE]
        if(anyNA(Vj)) next
        Hpb <- -cols[rows, , drop = FALSE]          # P x n
        prec <- prec - t(Hpb) %*% Vj %*% Hpb
      }
    }
  }
  V <- try(solve(prec), silent = TRUE)
  if(inherits(V, "try-error")) return(NULL)
  ## Undo the internal rescaling so the result is on the coefficient's own scale.
  bs <- attr(d$layout, "beta_scale")
  if(length(bs) == n) V <- V * outer(bs, bs)
  ## Shared or fixed coefficients (abilityBetaMap): back to one row per entry
  ## of the K x P matrix, a shared coefficient's variance on each entry it
  ## stands for and zero for an entry held at zero.
  if(!bigIRT_beta_identity(d$sdat)){
    Tm <- bigIRT_beta_T(d$sdat)
    V <- Tm %*% V %*% t(Tm); n <- nrow(V)
  }
  nm <- colnames(fit$pars$Abilitybeta)
  if(length(nm) && nrow(fit$pars$Abilitybeta) * length(nm) == n)
    dimnames(V) <- list(rep(nm, each = nrow(fit$pars$Abilitybeta)),
                        rep(nm, each = nrow(fit$pars$Abilitybeta)))
  V
}

## The item covariance as one matrix over every free item parameter, rows and
## columns named param[item], block diagonal across items (that is all the
## per-item blocks describe) and so sparse. Callers of vcov() expect one
## matrix, not itemInformation()'s P x P x Nitems array, which also has NA
## wherever an item has a parameter fixed.
bigIRT_item_vcov <- function(fit, ii){
  V <- ii$covariance; free <- ii$free
  lab <- as.character(fit$itemPars[[1]])
  if(length(lab) != dim(V)[3]) lab <- as.character(seq_len(dim(V)[3]))
  per <- lapply(seq_len(dim(V)[3]), function(j){
    f <- which(free[j, ])
    list(m = matrix(V[f, f, j], length(f), length(f)),
      n = paste0(colnames(free)[f], "[", lab[j], "]"))
  })
  per <- per[vapply(per, function(x) length(x$n) > 0L, logical(1))]
  nm <- unlist(lapply(per, `[[`, "n"))
  M <- Matrix::bdiag(lapply(per, `[[`, "m"))
  dimnames(M) <- list(nm, nm)
  M
}

#' Covariance matrices of a fit
#'
#' @param object A fit from [fitIRT()].
#' @param what `"item"`: the covariance of the item parameters, from
#'   [itemInformation()], block diagonal by item and on the scale the
#'   parameters are estimated on ([tidyIRT()] gives standard errors on the
#'   reported scale). `"covariate"`: the covariance of the covariate effects on
#'   ability, allowing for the item parameters being estimated; it needs
#'   `keepInternals = TRUE`. `"person"`: each person's posterior covariance of
#'   ability, given the item parameters.
#' @param cores Number of threads.
#' @param ... Not used.
#' @return For `"item"`, a sparse matrix with rows and columns named
#'   `B[item]`, `A[item]`, ...; for `"covariate"`, a matrix; for `"person"`, a
#'   K x K x persons array.
#' @examples
#' set.seed(1)
#' sim <- simIRT(Nsubs = 300, Nitems = 15, NitemsAnswered = 15, ASD = .2, BSD = 1,
#'   logitCMean = -20, logitCSD = 0)
#' fit <- fitIRT(sim$dat, pl = 2, cores = 1)
#' V <- vcov(fit)
#' sqrt(Matrix::diag(V))[1:6]
#' dim(vcov(fit, "person"))
#' @export
vcov.bigIRT_fit <- function(object, what = c("item", "covariate", "person"), cores = 1L, ...){
  bigIRT_local_threads(cores)
  what <- match.arg(what)
  switch(what,
    item = bigIRT_item_vcov(object, itemInformation(object, cores = cores)),
    covariate = bigIRT_covariate_vcov(object, cores = cores),
    person = bigIRT_person_covariance(object))
}

## ---------------------------------------------------------------------------
## Convergence
## ---------------------------------------------------------------------------

## Block-resolved convergence report.
##
## A single scaled norm is not enough on its own, for two reasons that pull in
## opposite directions. It sums over every parameter, so a small block whose
## gradient is naturally larger -- a covariate coefficient sums over all
## persons, an item parameter only over its own responses -- can dominate the
## total and block convergence while every item is settled. And because it is a
## sum, one badly stuck parameter among tens of thousands is invisible in it.
##
## So three things are reported rather than one. The per-block norms say which
## block is responsible. The worst per-parameter gradient in units of that
## parameter's own standard error says how far the least-settled parameter is
## from stationary, in a unit that means something. The Newton decrement
## g' H^-1 g is scale-free and estimates how much objective is still on the
## table, which is the quantity one actually cares about.
##
## One caution on the decrement: H here is the block-diagonal item curvature,
## the same model the Newton polish steps in. That makes it self-certifying --
## a run driven mainly by block-Newton will report a very small decrement
## because it has converged to the block-diagonal model, not necessarily to a
## better optimum. Measured on a 2,000-item fit, a mostly-Newton run reported a
## decrement of 8e-08 against 5e-06 for L-BFGS with a polish, while reaching a
## log-likelihood 0.06 lower. Compare decrements within one algorithm, and
## compare algorithms by the objective.
#' Convergence by parameter block
#'
#' Reports the final gradient by parameter block (item parameters, covariate
#' effects, prior means, correlations), which shows whether one small block
#' has not converged even when the overall gradient is small. Also reports the
#' largest gradient in units of that parameter's standard error, and the Newton
#' decrement, an estimate of how much the objective could still improve.
#'
#' @param fit A fit from [fitIRT()].
#' @param cores Number of threads.
#' @param se Compute the item information needed for the Newton decrement and
#'   the standard-error measure.
#' @return An object of class `bigIRT_convergence`, with `blocks`,
#'   `newton_decrement`, `objective_remaining`, `worst_parameter_se_units` and
#'   the fit's `certificate`.
#' @section Note:
#' The Newton decrement uses the block-diagonal item curvature, so compare it
#' between fits made by the same optimiser, and compare optimisers by their
#' objective. The verdict in `fit$laplaceStatus$converged` comes from the
#' fit's convergence certificate (`certify` in [irtControl()]), which is
#' returned here as `certificate`.
#' @seealso `plot(fit, "convergence")` ([plot.bigIRT_fit()]) for the
#'   optimiser's progress, iteration by iteration.
#' @examples
#' set.seed(1)
#' sim <- simIRT(Nsubs = 300, Nitems = 15, NitemsAnswered = 15, ASD = .2, BSD = 1,
#'   logitCMean = -20, logitCSD = 0)
#' fit <- fitIRT(sim$dat, pl = 2, cores = 1)
#' checkConvergence(fit)
#' @export
checkConvergence <- function(fit, cores = 1L, se = TRUE){
  bigIRT_local_threads(cores)
  g <- fit$optim$grad
  lay <- fit$optim$layout
  if(is.null(g) || is.null(lay))
    stop("This fit did not retain its gradient. Refit with a current bigIRT.")
  st <- fit$laplaceStatus
  slots <- lay[vapply(lay, length, integer(1)) > 0L]
  blocks <- data.frame(
    block = names(slots),
    n = vapply(slots, length, integer(1)),
    norm = vapply(slots, function(i) sqrt(sum(g[i]^2)), numeric(1)),
    max_abs = vapply(slots, function(i) max(abs(g[i])), numeric(1)),
    rms = vapply(slots, function(i) sqrt(mean(g[i]^2)), numeric(1)),
    row.names = NULL, stringsAsFactors = FALSE)
  blocks$share <- blocks$norm^2 / sum(blocks$norm^2)
  blocks <- blocks[order(-blocks$share), ]

  info <- NULL; newton <- NA_real_; worst <- NA_real_; worst_at <- NA_character_
  if(isTRUE(se)){
    info <- try(bigIRT_item_information(fit, cores = cores), silent = TRUE)
    if(!inherits(info, "try-error")){
      P <- length(info$active); ni <- info$n_items
      nd <- 0; wz <- 0; wlab <- NA_character_
      ## Each item over its free parameters (bigIRT_item_free_pos).
      fp <- bigIRT_item_free_pos(fit$prepared %||% fit$internals$sdat, info$active)
      for(j in seq_len(ni)){
        f <- !is.na(fp[, j])
        if(!any(f)) next
        idx <- bigIRT_item_coords(fp, lay, j)[f]
        if(anyNA(idx)) next
        gj <- g[idx]; Vj <- matrix(info$covariance[, , j], P, P)[f, f, drop = FALSE]
        if(anyNA(Vj)) next
        nd <- nd + as.numeric(t(gj) %*% Vj %*% gj)
        ## |g_i| * se_i is the parameter's distance from stationarity measured
        ## in its own standard errors, which is comparable across blocks.
        z <- abs(gj) * info$se[j, f]
        if(max(z, na.rm = TRUE) > wz){
          wz <- max(z, na.rm = TRUE)
          wlab <- sprintf("%s[%d]", info$active[f][which.max(z)], j)
        }
      }
      newton <- nd; worst <- wz; worst_at <- wlab
    } else info <- NULL
  }

  out <- list(
    converged = isTRUE(st$converged),
    reason = st$reason,
    scaled_gradient = as.numeric(st$last_item_grad_scaled),
    blocks = blocks,
    newton_decrement = newton,
    objective_remaining = if(is.finite(newton)) newton / 2 else NA_real_,
    worst_parameter_se_units = worst,
    worst_parameter = worst_at,
    certificate = st$certificate,
    n_parameters = length(g))
  class(out) <- "bigIRT_convergence"
  out
}

#' @export
print.bigIRT_convergence <- function(x, ...){
  cat(sprintf("bigIRT convergence: %s (%s)\n",
    if(isTRUE(x$converged)) "converged" else "NOT converged", x$reason %||% "unknown"))
  cat(sprintf("Scaled total gradient: %.3e over %d parameters\n",
    x$scaled_gradient, x$n_parameters))
  if(!is.null(x$certificate)) cat(bigIRT_certificate_line(x$certificate), "\n", sep = "")
  if(is.finite(x$newton_decrement))
    cat(sprintf("Newton decrement: %.3e  (objective still available: %.3e)\n",
      x$newton_decrement, x$objective_remaining))
  if(is.finite(x$worst_parameter_se_units))
    cat(sprintf("Worst parameter: %s at %.3f standard errors from stationary\n",
      x$worst_parameter, x$worst_parameter_se_units))
  cat("\nBy block:\n")
  b <- x$blocks
  b$share <- sprintf("%5.1f%%", 100 * b$share)
  b$norm <- signif(b$norm, 4); b$max_abs <- signif(b$max_abs, 4); b$rms <- signif(b$rms, 4)
  print(b, row.names = FALSE)
  ## Only worth saying when the fit has not settled. After the Newton polish the
  ## item blocks sit near zero, so whatever the polish does not touch holds most
  ## of a negligible total -- true, and no cause for concern.
  if(nrow(b) && !isTRUE(x$converged) && max(x$blocks$share) > 0.5 &&
     x$blocks$n[which.max(x$blocks$share)] < 20)
    cat("\nNote: most of the gradient norm sits in a very small block. The total\n",
        "norm is not a good convergence test in that situation.\n", sep = "")
  invisible(x)
}

## ---------------------------------------------------------------------------
## Information criteria
## ---------------------------------------------------------------------------

## Marginal log-likelihood, with person parameters integrated out.
##
## The Laplace objective is a log marginal likelihood, so the person parameters
## are not free parameters of it and must not be counted. With priors on, the
## objective is penalised and the reported value has the item prior density
## subtracted back off, so that what is returned is a likelihood rather than a
## posterior. The degrees of freedom are then the effective ones, which fall
## below the nominal count in proportion to how much the priors are doing.
##
## A joint-MAP fit maximises the joint posterior, which is not a likelihood of
## anything; but it estimates the same model, and that model's marginal
## likelihood can be evaluated at its estimates. fitIRT does so once, by the
## approximation the Laplace path would use (laplaceStatus$marginal_approx),
## and that value is reported here, so fits by either estimator sit on one
## scale. The joint mode is not the marginal's optimum, so as an objective
## (with the item prior) it cannot exceed a Laplace fit's; logLik() removes the
## prior, after which either can be the higher.
#' Log-likelihood and sample size of a fit
#'
#' `logLik()` gives the marginal log-likelihood, with the abilities integrated
#' out, at the fitted item parameters and without the item priors. For a joint
#' MAP fit (`marginalApprox = "map"`) it is the marginal likelihood of the same
#' model at the MAP estimates, so fits by either estimator can be compared.
#' `nobs()` gives the number of persons or of responses.
#'
#' @param object A fit from [fitIRT()].
#' @param effective Report the effective number of parameters as `df`. Priors
#'   shrink the estimates, so this is smaller than the count of parameters,
#'   which is kept as `nominal_df`.
#' @param cores Number of threads.
#' @param type `"persons"` or `"responses"`.
#' @param ... Not used.
#' @return `logLik()`: an object of class `logLik`, with attributes `df`,
#'   `nominal_df`, `nobs` (persons) and `penalised`. `nobs()`: an integer.
#' @examples
#' set.seed(1)
#' sim <- simIRT(Nsubs = 300, Nitems = 15, NitemsAnswered = 15, ASD = .2, BSD = 1,
#'   logitCMean = -20, logitCSD = 0)
#' fit <- fitIRT(sim$dat, pl = 2, cores = 1)
#' logLik(fit)
#' logLik(fit, effective = FALSE)  # df counts the parameters
#' AIC(fit)
#' nobs(fit, "responses")
#' @export
logLik.bigIRT_fit <- function(object, effective = TRUE, cores = 1L, ...){
  bigIRT_local_threads(cores)
  map <- identical(object$backend, "map")
  val <- if(map) object$laplaceStatus$marginal_logLik else object$optim$logLik %||% object$logLik
  if(!isTRUE(is.finite(val)))
    stop(if(map) "This MAP fit carries no marginal likelihood (it could not be evaluated at the fitted point)."
      else "This fit carries no objective value.")
  sdat <- object$prepared
  penalised <- isTRUE(as.logical(sdat$dopriors))
  N <- as.numeric(sdat$Nsubs); K <- as.numeric(sdat$Nscales)

  ## The optimiser objective is not a log-likelihood and must not be reported
  ## as one. Two things separate them, both constant in the parameters and so
  ## invisible to the fit, but not to AIC or to anyone comparing against other
  ## software.
  ##
  ## First, with priors on, the objective carries the item prior density; a
  ## likelihood does not.
  ##
  ## Second, the person prior enters as a kernel without its normalising
  ## constant, so the objective is high by N*(K/2)*log(2*pi) and low by
  ## (N/2)*log|precision| -- the latter already added when the latent
  ## correlation is estimated, and omitted otherwise.
  ##
  ## Checked against dense quadrature at the fitted parameters: uncorrected the
  ## objective was 6.5 per cent adrift, corrected it agrees to 0.04 per cent,
  ## the remainder being the Laplace approximation itself.
  ipv <- if(map) object$laplaceStatus$marginal_item_prior else object$laplaceStatus$item_prior_value
  if(isTRUE(is.finite(ipv))) val <- val - as.numeric(ipv)
  if(!isTRUE(object$laplaceStatus$estimated_corr)){
    ## The prior the objective was evaluated with: abilityPrior$precision
    ## describes the reported metric, which normalise = TRUE changes.
    ld <- object$laplaceStatus$ability_prior_logdet
    if(is.null(ld)){
      Lam <- object$abilityPrior$precision
      d <- if(!is.null(Lam)) suppressWarnings(determinant(as.matrix(Lam), logarithm = TRUE)) else NULL
      ld <- if(!is.null(d) && d$sign > 0) as.numeric(d$modulus) else NA_real_
    }
    if(isTRUE(is.finite(ld))) val <- val + 0.5 * N * ld
  }
  val <- val - N * (K / 2) * log(2 * pi)
  nominal <- length(object$optim$grad %||% numeric(0))
  df <- nominal
  if(penalised && isTRUE(effective)){
    ii <- try(bigIRT_item_information(object, cores = cores), silent = TRUE)
    if(!inherits(ii, "try-error")){
      ## Item blocks contribute their effective count; anything outside them
      ## (covariates, means, correlations) is unpenalised or weakly so and is
      ## counted at face value. The blocks hold only the parameters items have
      ## free, not n_items of each.
      item_nominal <- sum(!is.na(bigIRT_item_free_pos(sdat, ii$active)))
      df <- ii$edf_total + max(nominal - item_nominal, 0)
    }
  }
  structure(as.numeric(val), df = df, nobs = as.integer(sdat$Nsubs),
    nominal_df = nominal, penalised = penalised, class = "logLik")
}

#' @rdname logLik.bigIRT_fit
#' @export
nobs.bigIRT_fit <- function(object, type = c("persons", "responses"), ...){
  type <- match.arg(type)
  if(identical(type, "persons")) as.integer(object$prepared$Nsubs) else as.integer(object$prepared$Nobs)
}

## Information criteria for a marginal IRT fit.
##
## Person parameters are integrated out of the marginal likelihood, so they are
## not counted here -- for a joint-MAP fit too, whose logLik() is the same
## model's marginal likelihood at its estimates. That is the standard marginal (MML) convention and it is
## also the only defensible one for these fits: the person parameters are not
## estimated freely, and counting them would penalise a model for the size of
## its sample.
##
## Two sample sizes are in play for BIC and they answer different questions.
## Persons are the independent units of the marginal likelihood, which is the
## conventional choice. Responses are what the item parameters are actually
## estimated from. Both are reported rather than one being chosen silently.
#' AIC and BIC for a marginal fit
#'
#' Abilities are integrated out of the marginal likelihood, so they are not
#' counted as parameters. Each criterion is given with the effective and the
#' nominal number of parameters, and BIC with persons and with responses as the
#' sample size.
#'
#' @param fit A fit from [fitIRT()].
#' @param cores Number of threads.
#' @return A data frame with the criterion, the kind of degrees of freedom and
#'   of sample size, the degrees of freedom and the value.
#' @examples
#' set.seed(1)
#' sim <- simIRT(Nsubs = 300, Nitems = 15, NitemsAnswered = 15, ASD = .2, BSD = 1,
#'   logitCMean = -20, logitCSD = 0)
#' fit <- fitIRT(sim$dat, pl = 2, cores = 1)
#' informationCriteria(fit)
#' @export
informationCriteria <- function(fit, cores = 1L){
  bigIRT_local_threads(cores)
  ll <- logLik.bigIRT_fit(fit, effective = TRUE, cores = cores)
  edf <- as.numeric(attr(ll, "df"))
  ndf <- as.numeric(attr(ll, "nominal_df"))
  v <- as.numeric(ll)
  np <- as.integer(fit$prepared$Nsubs); nr <- as.integer(fit$prepared$Nobs)
  out <- data.frame(
    criterion = c("AIC", "AIC", "BIC", "BIC", "BIC", "BIC"),
    df_type   = c("effective", "nominal", "effective", "nominal", "effective", "nominal"),
    n_type    = c(NA, NA, "persons", "persons", "responses", "responses"),
    df        = c(edf, ndf, edf, ndf, edf, ndf),
    value     = c(-2 * v + 2 * edf, -2 * v + 2 * ndf,
                  -2 * v + log(np) * edf, -2 * v + log(np) * ndf,
                  -2 * v + log(nr) * edf, -2 * v + log(nr) * ndf),
    stringsAsFactors = FALSE)
  attr(out, "logLik") <- v
  attr(out, "penalised") <- isTRUE(attr(ll, "penalised"))
  out
}

## ---------------------------------------------------------------------------
## Held-out scoring
## ---------------------------------------------------------------------------

## Predictive performance on the responses excluded from fitting.
##
## The item base rate is the honest benchmark: it predicts each item's training
## success rate and ignores the person, so it is the fitted model with its
## discrimination set to zero and therefore sits inside the model's own
## parameter space.
#' Prediction of held-out responses
#'
#' Scores the responses left out of the fit by `trainingRows`: log loss, Brier
#' score, AUC and accuracy. For comparison it also gives the Brier score of
#' predicting each item's training success rate, which is the model with every
#' loading at zero.
#'
#' @param fit A fit from [fitIRT()] made with `trainingRows`.
#' @param eps Probabilities are kept within `eps` of 0 and 1 for the log loss.
#' @return A list with the number of held-out responses, log loss, Brier
#'   score, AUC, accuracy and the item success-rate Brier score; `NULL` when
#'   nothing was held out.
#' @family held-out evaluation
#' @examples
#' set.seed(1)
#' sim <- simIRT(Nsubs = 300, Nitems = 15, NitemsAnswered = 15, ASD = .2, BSD = 1,
#'   logitCMean = -20, logitCSD = 0)
#' train <- sample(nrow(sim$dat), 0.8 * nrow(sim$dat))
#' fit <- fitIRT(sim$dat, pl = 2, trainingRows = train, cores = 1)
#' heldoutResponseMetrics(fit)
#' @export
heldoutResponseMetrics <- function(fit, eps = 1e-12){
  sdat <- fit$prepared
  ord <- fit$pars$originalRow
  p_in <- fit$pars$pcorrect
  if(is.null(p_in) || is.null(ord))
    stop("This fit carries no per-response predictions.")
  ## sdat is in internal (person-sorted) order; predictions are mapped back to
  ## input order, so cross between them with originalRow rather than assuming.
  heldout <- which(as.integer(sdat$trainingLogical) == 0L)
  if(!length(heldout)) return(NULL)
  p <- p_in[ord[heldout]]
  y <- as.numeric(sdat$score)[heldout]
  ok <- is.finite(p) & is.finite(y)
  if(!any(ok)) return(NULL)
  ph <- pmin(pmax(p[ok], eps), 1 - eps); yh <- y[ok]
  logloss <- -mean(yh * log(ph) + (1 - yh) * log(1 - ph))
  brier <- mean((ph - yh)^2)
  ## AUC by rank, which needs no package and no binning.
  r <- rank(ph); n1 <- sum(yh == 1); n0 <- sum(yh == 0)
  auc <- if(n1 > 0 && n0 > 0) (sum(r[yh == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) else NA_real_
  ## Item base rate: each item predicted at its training success rate, ignoring
  ## the person.  A two-parameter logistic with zero discrimination, so it lies
  ## inside the fitted model own parameter space and is a fair floor.
  base_brier <- NA_real_
  itm <- as.integer(sdat$item)
  if(length(itm) == length(sdat$score)){
    trn <- which(as.integer(sdat$trainingLogical) == 1L)
    rate <- tapply(as.numeric(sdat$score)[trn], itm[trn], mean)
    bp <- rate[as.character(itm[heldout][ok])]
    bp[is.na(bp)] <- mean(as.numeric(sdat$score)[trn])
    base_brier <- mean((as.numeric(bp) - yh)^2)
  }
  list(heldout_responses = sum(ok), log_loss = logloss, brier = brier, auc = auc,
       accuracy = mean((ph > 0.5) == (yh == 1)), item_base_brier = base_brier)
}

## ---------------------------------------------------------------------------
## PSIS-LOO
## ---------------------------------------------------------------------------

## Approximate leave-one-out cross-validation over responses.
##
## The Laplace backend leaves a Gaussian posterior for each person, so draws
## from it can be importance-weighted in the usual way and handed to `loo`.
## What this does *not* carry is item parameter uncertainty: the item block
## stays at its mode, so the result is conditional on it. That is mild when
## persons greatly outnumber the responses per item and it is the same
## approximation any empirical-Bayes LOO makes, but it should be stated.
##
## Pareto k is the check that matters. If it is large for many responses the
## Gaussian posterior is a poor importance proposal and the estimate should not
## be trusted; held-out cross-validation does not have that failure mode and is
## the better tool when it happens.
#' Approximate leave-one-out cross-validation by response
#'
#' Pareto-smoothed importance sampling (PSIS) estimate of the log-likelihood
#' of each training response with that response left out. Each person's
#' ability is drawn from their approximate normal posterior, and the
#' log-likelihood of every response under those draws is passed to
#' [loo::loo()], so there is one pointwise value per response. Item
#' parameters are held at their estimates, so the result is conditional on
#' them; this matters little when persons far outnumber the responses per
#' item. Check the Pareto k values. To measure prediction for new persons,
#' hold out whole persons with `trainingRows` and use
#' [heldoutPersonLogLik()].
#'
#' @param fit A fit from [fitIRT()].
#' @param draws Draws per person.
#' @param persons Optional subset of persons, for data too large to hold a
#'   draws-by-responses matrix.
#' @param seed Optional seed for the draws.
#' @param cores Number of threads for the kernels and for [loo::loo()].
#' @return An object of class `loo`, with one pointwise row per response.
#' @family held-out evaluation
#' @examples
#' \donttest{
#' if (requireNamespace("loo", quietly = TRUE)) {
#' set.seed(1)
#' sim <- simIRT(Nsubs = 300, Nitems = 15, NitemsAnswered = 15, ASD = .2, BSD = 1,
#'   logitCMean = -20, logitCSD = 0)
#' fit <- fitIRT(sim$dat, pl = 2, cores = 1)
#' looIRT(fit, draws = 200, seed = 1)
#' }
#' }
#' @export
looIRT <- function(fit, draws = 500L, persons = NULL, seed = NULL, cores = 1L){
  bigIRT_local_threads(cores)
  if(!requireNamespace("loo", quietly = TRUE))
    stop("looIRT needs the 'loo' package. install.packages('loo')")
  bigIRT_local_seed(seed)
  sdat <- fit$prepared
  K <- as.integer(sdat$Nscales)
  mode <- as.matrix(fit$personPosterior$mode)
  Sig <- bigIRT_person_covariance(fit)
  ids <- as.integer(sdat$id)
  keep_person <- if(is.null(persons)) seq_len(sdat$Nsubs) else
    sort(sample.int(sdat$Nsubs, min(as.integer(persons), sdat$Nsubs)))
  sel <- ids %in% keep_person
  ## `sdat` (fit$prepared) carries the training flag as `trainingLogical`. It
  ## has no `trainingRows` field, so filtering on that name would silently
  ## keep every held-out response, scored as if part of the training
  ## likelihood.
  sel <- sel & (as.integer(sdat$trainingLogical) == 1L)
  rows <- which(sel)
  S <- as.integer(draws)
  if(S * length(rows) > 4e8)
    stop(sprintf("That is %.1f billion log-likelihood entries. Pass `persons=` to subsample.",
      S * length(rows) / 1e9))

  ## Draw once per person, then evaluate every retained response under those
  ## draws. Cholesky per person; K is small, so this is cheap.
  theta <- array(0, c(S, sdat$Nsubs, K))
  for(i in keep_person){
    Si <- matrix(Sig[, , i], K, K)
    ch <- tryCatch(chol(Si + diag(1e-10, K)), error = function(e) NULL)
    if(is.null(ch)) ch <- diag(sqrt(pmax(diag(Si), 0)), K)
    theta[, i, ] <- matrix(rep(mode[i, ], each = S), S, K) +
      matrix(stats::rnorm(S * K), S, K) %*% ch
  }

  re <- fit$rowEffective
  if(is.null(re) || is.null(re$loadings))
    stop("This fit carries no row-effective item parameters; PSIS-LOO needs them.")
  lo <- as.matrix(re$loadings)[rows, , drop = FALSE]
  b <- as.numeric(re$b)[rows]; cc <- as.numeric(re$c)[rows]; dd <- as.numeric(re$d)[rows]
  y <- as.numeric(sdat$score)[rows]; pid <- ids[rows]

  ## `theta` draws are around the BASE ability (personPosterior$mode omits the
  ## person-covariate term, like thetaBase everywhere else in this file); the
  ## offset x_row'beta has to be added per row, using that row's own covariate
  ## value, the same way bigIRT_row_ability() builds the reported
  ## fit$pars$Ability. personPreds are stored per response, not per person, so
  ## a within-person covariate is not necessarily constant across a person's
  ## own rows.
  ability_offset <- matrix(0, length(rows), K)
  if(isTRUE(sdat$NpersonPreds > 0) && length(fit$pars$Abilitybeta)){
    person_pred <- as.matrix(sdat$personPreds)[rows, , drop = FALSE]
    ability_offset <- person_pred %*% t(as.matrix(fit$pars$Abilitybeta))
  }

  ll <- matrix(NA_real_, S, length(rows))
  for(s in seq_len(S)){
    th <- theta[s, pid, , drop = TRUE]
    if(is.null(dim(th))) th <- matrix(th, ncol = K)
    th <- th + ability_offset
    eta <- rowSums(lo * th) - b
    g <- inv_logit(eta)
    p <- pmin(pmax(cc + (dd - cc) * g, 1e-12), 1 - 1e-12)
    ll[s, ] <- y * log(p) + (1 - y) * log(1 - p)
  }
  r_eff <- loo::relative_eff(exp(ll), chain_id = rep(1L, S))
  res <- loo::loo(ll, r_eff = r_eff, cores = cores)
  attr(res, "bigIRT") <- list(persons = length(keep_person), responses = length(rows),
    draws = S, conditional_on_item_parameters = TRUE)
  res
}
