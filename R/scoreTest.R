## Score tests from the contributions in R/scores.R, whose header explains
## the construction: LM tests of covariate effects on item parameters and on
## ability, fluctuation tests, DTF and purification.

## Packed column of the information entry for slots a, b (indices into the
## output slots), upper triangle by column.
bigIRT_score_pack_index <- function(a, b){
  lo <- pmin(a, b); hi <- pmax(a, b)
  hi * (hi - 1L) / 2L + lo
}

## A symmetric pseudo-inverse and its rank, dropping directions below a
## relative tolerance: a slot can be free and still carry no information here.
bigIRT_score_pinv <- function(M, rtol = 1e-10){
  M <- (M + t(M)) / 2
  if(!length(M)) return(list(inv = M, rank = 0L))
  e <- eigen(M, symmetric = TRUE)
  tol <- rtol * max(abs(e$values), 1e-300)
  keep <- e$values > tol
  inv <- if(any(keep)) e$vectors[, keep, drop = FALSE] %*%
    (t(e$vectors[, keep, drop = FALSE]) / e$values[keep]) else M * 0
  list(inv = inv, rank = sum(keep), root = if(any(keep)) e$vectors[, keep, drop = FALSE] %*%
    (t(e$vectors[, keep, drop = FALSE]) / sqrt(e$values[keep])) else M * 0)
}

## Kronecker-structured information between two sets of directions, each a
## basis (columns of X, Y over the units) times slots: entry
## sum_u X_ua Y_ub I_u[f, g], ordered slot-major, basis-minor.
bigIRT_score_kron <- function(X, Y, info, sx, sy){
  nx <- ncol(X); ny <- ncol(Y)
  out <- matrix(0, nx * length(sx), ny * length(sy))
  for(i in seq_along(sx)) for(j in seq_along(sy)){
    w <- info[, bigIRT_score_pack_index(sx[i], sy[j])]
    out[(i - 1L) * nx + seq_len(nx), (j - 1L) * ny + seq_len(ny)] <- crossprod(X * w, Y)
  }
  out
}

## The outer product of each unit's scores, packed like the information
## columns: the OPG estimate of each unit's information.
bigIRT_score_opg <- function(S){
  ns <- ncol(S); out <- matrix(0, nrow(S), ns * (ns + 1L) / 2L)
  for(b in seq_len(ns)) for(a in seq_len(b)) out[, bigIRT_score_pack_index(a, b)] <- S[, a] * S[, b]
  out
}

## Each unit's expected information. A response's marginal score in its
## item's parameters is exactly the score of the Bernoulli p(y_r | y_-r), the
## response given the person's other responses, whose probability ppred
## depends on the item's parameters through every node: s = (y - ppred) /
## (ppred (1 - ppred)) d ppred/d psi. That model's Fisher information,
## (d ppred)(d ppred)' / (ppred (1 - ppred)), is the conditional variance of
## the score given the other responses -- positive semidefinite, free of the
## response itself, and unbiased for the score's variance -- and recovered
## from the score as s s' ppred (1 - ppred) / (y - ppred)^2.
bigIRT_score_expected_info <- function(S, y, ppred){
  f <- ppred * (1 - ppred) / (y - ppred)^2
  bigIRT_score_opg(S) * f
}

## Score in a set of directions: sum_u X_ua s_u[f], slot-major, basis-minor.
bigIRT_score_kron_s <- function(X, S, sx)
  as.numeric(vapply(sx, function(f) as.numeric(crossprod(X, S[, f])), numeric(ncol(X))))

## The C(alpha) pieces for one item (or one person-side block): the efficient
## score and its variance for directions G x test slots, with Nb x nuis slots
## projected out. Returns U (raw), Ustar, V. `ntrans`, when given, maps the
## Nb x nuis directions (slot-major, basis-minor) onto the nuisance the model
## actually has: a coefficient shared across dimensions is one direction, the
## sum of its entries', and one held at zero is none
## (bigIRT_score_nuis_map). Projecting each entry out separately would remove
## exactly what a test of an effect differing by dimension is after.
##
## `persons` (one label per unit): units are responses, and some persons gave
## more than one response to the item (a repeated attempt). Each response's
## score is exact, and their sum is the person's score, but the information
## is a sum over responses and leaves out the covariance between one person's
## responses. That covariance is added, estimated from the projected scores:
## sum over persons of (sum u_r)(sum u_r)' minus sum over responses of u_r u_r'.
## It is exactly zero for a person with one response. On Mindsteps (12 per cent
## of responses in a repeated pair) leaving it out flags DIF along a repeat
## attempt flag on 916 items, where 742 survive with it.
bigIRT_score_lm_pieces <- function(G, Nb, S, info, test, nuis, ntrans = NULL, persons = NULL,
                                   repeat_cov = TRUE){
  Sg <- bigIRT_score_kron_s(G, S, test)
  Sn <- bigIRT_score_kron_s(Nb, S, nuis)
  Igg <- bigIRT_score_kron(G, G, info, test, test)
  Ign <- bigIRT_score_kron(G, Nb, info, test, nuis)
  Inn <- bigIRT_score_kron(Nb, Nb, info, nuis, nuis)
  if(!is.null(ntrans)){
    Sn <- as.numeric(crossprod(ntrans, Sn)); Ign <- Ign %*% ntrans
    Inn <- crossprod(ntrans, Inn %*% ntrans)
  }
  pin <- bigIRT_score_pinv(Inn)
  Bt <- Ign %*% pin$inv
  V <- Igg - Bt %*% t(Ign)
  ## (repeat_cov = FALSE leaves the covariance out, for comparison only.)
  if(!is.null(persons) && anyDuplicated(persons) && isTRUE(repeat_cov)){
    rep_p <- persons %in% persons[duplicated(persons)]
    unit <- function(X, sl) do.call(cbind, lapply(sl, function(f) X[rep_p, , drop = FALSE] * S[rep_p, f]))
    Rg <- unit(G, test); Rn <- unit(Nb, nuis)
    if(!is.null(ntrans)) Rn <- Rn %*% ntrans
    Ru <- Rg - Rn %*% t(Bt)
    Rp <- rowsum(Ru, persons[rep_p], reorder = FALSE)
    V <- V + crossprod(Rp) - crossprod(Ru)
  }
  list(U = Sg, Ustar = as.numeric(Sg - Bt %*% Sn), V = V)
}

## The person-side nuisance as the model has it, for bigIRT_score_lm_pieces'
## `ntrans`: an intercept on each dimension, then each person predictor's
## free coefficients as the fit's abilityBetaMap shares or zeroes them. Rows
## are the Nb x slot directions (slot-major; Nb is the intercept, then the P
## predictors), columns the K intercepts and then the free coefficients. NULL
## without a map.
bigIRT_score_nuis_map <- function(map, K, P){
  if(is.null(map) || length(map) != K * P) return(NULL)
  m <- matrix(as.integer(map), K, P); nf <- max(c(0L, m))
  Tn <- matrix(0, K * (1L + P), K + nf)
  for(k in seq_len(K)){
    Tn[(k - 1L) * (1L + P) + 1L, k] <- 1
    for(p in seq_len(P)) if(m[k, p] > 0L) Tn[(k - 1L) * (1L + P) + 1L + p, K + m[k, p]] <- 1
  }
  Tn
}

## Basis for a covariate over the units (R/basis.R): treatment indicators, the
## centred value, or a natural spline (knots fixed from all units, so every
## item shares one basis). `at` evaluates it at given covariate values, for
## effect contrasts.
bigIRT_score_basis <- function(z, form, df){
  if(form == "factor") return(bigIRT_covariate_basis(z, "factor"))
  if(form == "linear"){
    z <- as.numeric(z); mz <- mean(z)
    X <- bigIRT_covariate_basis(z, "linear") - mz
    attr(X, "at") <- function(q) matrix(q - mz, ncol = 1L)
    return(X)
  }
  bigIRT_covariate_basis(z, "spline", df)
}

## The covariates as one value per unit (response row or person).
bigIRT_score_covariates <- function(sc, covariates, level){
  if(is.atomic(covariates) && is.null(dim(covariates)))
    covariates <- data.frame(z = covariates)
  covariates <- as.data.frame(covariates)
  id_col <- intersect(c(sc$id_name, "id"), names(covariates))[1]
  if(identical(level, "auto")) level <- if(!is.na(id_col)) "person" else "row"
  if(identical(level, "person")){
    if(is.na(id_col)) stop("Person-level covariates need an `", sc$id_name, "` column.")
    key <- as.character(covariates[[id_col]])
    if(anyDuplicated(key)) stop("Person-level covariates must have one row per person.")
    vars <- setdiff(names(covariates), id_col)
    m <- match(sc$person_labels, key)
    if(anyNA(m)) stop(sum(is.na(m)), " persons in the fit have no row in `covariates`.")
    out <- lapply(vars, function(v) covariates[[v]][m])
    names(out) <- vars
    return(list(level = "person", values = out))
  }
  if(nrow(covariates) != sc$n_input_rows)
    stop("Row-level covariates need one row per row of the data passed to fitIRT() (",
      sc$n_input_rows, "); for person-level ones include an `", sc$id_name, "` column.")
  out <- lapply(covariates, function(v) v)
  list(level = "row", values = out)
}

## Grid of breakpoints for a fluctuation test: blocks of consecutive units in
## covariate order, ties kept together, at most `ngrid` of them.
bigIRT_score_blocks <- function(z, ngrid){
  o <- order(z)
  zs <- z[o]
  u <- unique(zs)
  grp <- match(zs, u)
  if(length(u) > ngrid){
    cut <- unique(stats::quantile(seq_along(zs), probs = seq_len(ngrid - 1L) / ngrid, type = 1, names = FALSE))
    brk <- unique(grp[cut])
    grp <- findInterval(grp, brk + 0.5) + 1L
  }
  block <- integer(length(z)); block[o] <- grp
  block
}

## Kolmogorov-type tail of sup |Brownian bridge|.
bigIRT_sup_bb_cdf <- function(x){
  if(x <= 0) return(0)
  k <- 1:100
  1 - 2 * sum((-1)^(k + 1) * exp(-2 * k^2 * x^2))
}

## The fluctuation test for one unit set: the process of the efficient score
## at every breakpoint, its exact covariance from the information accrued
## between breakpoints, and simulated p-values for three functionals.
bigIRT_score_fluct <- function(z, S, info, Nb, test, nuis, ngrid, trim, nsim, ntrans = NULL){
  n <- length(z)
  block <- bigIRT_score_blocks(z, ngrid)
  M <- max(block)
  if(M < 3L) return(NULL)
  p <- length(test)
  ## Block sums of the tested scores, the tested information, and the
  ## tested-by-nuisance information.
  Sb <- rowsum(S[, test, drop = FALSE], block, reorder = TRUE)
  Ipp <- vapply(seq_len(p * p), function(ij){
    i <- (ij - 1L) %% p + 1L; j <- (ij - 1L) %/% p + 1L
    rowsum(info[, bigIRT_score_pack_index(test[i], test[j])], block, reorder = TRUE)[, 1]
  }, numeric(M))
  Ipp <- matrix(Ipp, nrow = M)
  ## Tested-by-nuisance blocks: for slot test[i] and nuisance direction
  ## (basis column a of Nb, slot nuis[f]).
  nn <- ncol(Nb) * length(nuis)
  Ipn <- array(0, c(M, p, nn))
  for(i in seq_len(p)) for(f in seq_along(nuis)) for(a in seq_len(ncol(Nb))){
    w <- info[, bigIRT_score_pack_index(test[i], nuis[f])] * Nb[, a]
    Ipn[, i, (f - 1L) * ncol(Nb) + a] <- rowsum(w, block, reorder = TRUE)[, 1]
  }
  Inn <- bigIRT_score_kron(Nb, Nb, info, nuis, nuis)
  Sn <- bigIRT_score_kron_s(Nb, S, nuis)
  ## The model's own nuisance (bigIRT_score_lm_pieces).
  if(!is.null(ntrans)){
    Sn <- as.numeric(crossprod(ntrans, Sn)); Inn <- crossprod(ntrans, Inn %*% ntrans)
    Ipn2 <- array(0, c(M, p, ncol(ntrans)))
    for(i in seq_len(p)) Ipn2[, i, ] <- matrix(Ipn[, i, ], nrow = M) %*% ntrans
    Ipn <- Ipn2; nn <- ncol(ntrans)
  }
  pin <- bigIRT_score_pinv(Inn)
  ## Cumulate over blocks; drop the last breakpoint (the whole sample).
  cS <- apply(Sb, 2, cumsum); if(is.null(dim(cS))) cS <- matrix(cS, nrow = M)
  cI <- apply(Ipp, 2, cumsum); if(is.null(dim(cI))) cI <- matrix(cI, nrow = M)
  cN <- apply(Ipn, c(2, 3), cumsum); if(length(dim(cN)) < 3L) cN <- array(cN, c(M, p, nn))
  m_use <- seq_len(M - 1L)
  m1 <- length(m_use)
  ## Projected process C*(m) = C(m) - Ipn(m) Inn^- Sn, and the covariance
  ## K(m, m') = Ipp(min) - Ipn(m) Inn^- Ipn(m')'.
  proj <- pin$inv %*% Sn
  Cst <- matrix(0, m1, p)
  L <- matrix(0, m1 * p, nn)   # rows (m, i), m fastest
  for(i in seq_len(p)){
    Li <- matrix(cN[m_use, i, ], nrow = m1)
    L[(i - 1L) * m1 + seq_len(m1), ] <- Li
    Cst[, i] <- cS[m_use, i] - Li %*% proj
  }
  Kmat <- matrix(0, m1 * p, m1 * p)
  mm <- outer(m_use, m_use, pmin)
  for(i in seq_len(p)) for(j in seq_len(p)){
    Kmat[(i - 1L) * m1 + seq_len(m1), (j - 1L) * m1 + seq_len(m1)] <-
      matrix(cI[mm, (j - 1L) * p + i], m1, m1)
  }
  Kmat <- Kmat - L %*% pin$inv %*% t(L)
  Kmat <- (Kmat + t(Kmat)) / 2
  ## Standardisation for DM and CvM: the total information in the tested
  ## slots. Not after projection -- the tested slots are among the projected
  ## ones, so that is zero -- but before: under uniform accrual the projected
  ## process has covariance t(1 - t) times this, a standard bridge once scaled.
  Dr <- bigIRT_score_pinv(matrix(cI[M, ], p, p))$root
  if(!all(is.finite(Dr)) || all(Dr == 0)) return(NULL)
  tau <- cumsum(tabulate(block, M))[m_use] / n
  w <- diff(c(0, tau, 1))[seq_len(m1)]
  inner <- which(tau >= trim & tau <= 1 - trim)
  if(!length(inner)) inner <- seq_len(m1)
  Kd <- lapply(inner, function(m){
    ix <- (seq_len(p) - 1L) * m1 + m
    bigIRT_score_pinv(Kmat[ix, ix, drop = FALSE])$inv
  })
  ## The three functionals for a batch of paths X (nd x m1 p, breakpoint
  ## fastest within slot), vectorised over the paths.
  stats_of <- function(X){
    nd <- nrow(X)
    blk <- function(i) X[, (i - 1L) * m1 + seq_len(m1), drop = FALSE]
    dm <- numeric(nd); cvm <- numeric(nd)
    for(i in seq_len(p)){
      Wi <- 0
      for(j in seq_len(p)) if(Dr[i, j] != 0) Wi <- Wi + Dr[i, j] * blk(j)
      if(length(Wi) == 1L) Wi <- matrix(0, nd, m1)
      dm <- pmax(dm, apply(abs(Wi), 1, max))
      cvm <- cvm + as.numeric(Wi^2 %*% w)
    }
    lm_t <- rep(-Inf, nd)
    for(k in seq_along(inner)){
      v <- X[, (seq_len(p) - 1L) * m1 + inner[k], drop = FALSE]
      lm_t <- pmax(lm_t, rowSums((v %*% Kd[[k]]) * v))
    }
    cbind(DM = dm, CvM = cvm, maxLM = lm_t)
  }
  obs <- stats_of(matrix(as.numeric(Cst), nrow = 1L))[1, ]
  ## Simulate the Gaussian process with covariance K, adaptively: more draws
  ## for a p-value near the resolution of the first batch.
  e <- eigen(Kmat, symmetric = TRUE)
  keep_e <- e$values > 1e-12 * max(e$values, 1e-300)
  R <- e$vectors[, keep_e, drop = FALSE] %*% diag(sqrt(e$values[keep_e]), sum(keep_e))
  draw_p <- function(R0, nd){
    Z <- matrix(stats::rnorm(nd * ncol(R0)), nd, ncol(R0))
    sims <- stats_of(Z %*% t(R0))
    colSums(sims >= rep(obs, each = nd))
  }
  ge <- draw_p(R, nsim); tot <- nsim
  if(any((ge + 1) / (tot + 1) < 20 / nsim)){
    ge <- ge + draw_p(R, 9L * nsim); tot <- tot + 9L * nsim
  }
  pv <- (ge + 1) / (tot + 1)
  list(n = n, blocks = M, stat = obs, p = pv,
    p_bb = 1 - bigIRT_sup_bb_cdf(obs[["DM"]])^p)
}

#' Score-based tests of covariate relations after a fit
#'
#' Tests whether item parameters depend on a covariate (differential item
#' functioning, uniform or not), or whether ability does, using only the
#' fitted model's score contributions ([scoreContributions()]). No model is
#' refitted, so any number of covariates can be screened after one large fit.
#'
#' Two families of test are available.
#' \describe{
#'   \item{Parametric (`form = "linear"`, `"spline"`, `"factor"`)}{The score
#'     (Lagrange multiplier) test of adding the covariate, through the chosen
#'     basis, to the tested parameters. Exact chi-square reference. Each test
#'     also gives the one-step estimate of the coefficients it tests -- for
#'     items, what [fitIRT()] with the covariate in `BitemPreds` (or
#'     `AitemPreds`, ...) and `itemSpecificBetas = TRUE` would estimate, on the
#'     same coordinates; for ability, what it would estimate with the
#'     covariate in `personPreds` -- with a standard error.}
#'   \item{Fluctuation (`form = "fluctuation"`)}{The nonparametric CUSUM tests
#'     of Merkle and Zeileis (double maximum `DM`, Cramer-von Mises `CvM`,
#'     `maxLM`), which order persons by the covariate and need no functional
#'     form. The process's covariance is computed from the information
#'     accrued between breakpoints and the p-values are simulated from it,
#'     so they stay valid when information does not accrue uniformly along
#'     the covariate (impact does that). `p_DM_bb` is the classical Brownian
#'     bridge p-value, for comparison.}
#' }
#' In both, each item's own other parameters are projected out exactly
#' (Neyman's C(alpha) construction), so testing one parameter while the others
#' are estimated is accounted for, and the small pull of the item priors on the
#' fit is too.
#'
#' **Impact.** A covariate related to ability has to be in the ability model
#' for its DIF tests to be valid; otherwise every item inherits the
#' unmodelled ability difference. When `fit` is a fit and the covariate is not
#' among its `personPreds`, `adjust = "auto"` (the default) puts it there
#' after the fact: a natural spline of it (`adjustDf` degrees of freedom), or
#' indicators for a factor, centred, enters the ability regression, its
#' coefficients are estimated with the item parameters held, and the
#' contributions are recomputed under that model before testing. A
#' response-level covariate enters per response, so ability may also change
#' with it within person (age at the response, say). The item parameters stay
#' as the fit estimated them, without the covariate; each item's test projects
#' out the resulting discrepancy in its own parameters. `adjust = "none"`
#' tests against the fit as it is, and then warns when a person-level
#' covariate is related to ability but absent from the model.
#' The same is true of the uniform part of DIF that every item shares: it is
#' indistinguishable from an ability difference, and DIF is measured relative
#' to it.
#'
#' **Purification.** When several items have DIF in the same direction, their
#' DIF pulls every person's ability posterior (and the ability model's
#' coefficient on the covariate) towards explaining it, and the clean items
#' then show DIF the other way. `purify = TRUE` screens, flags the items whose
#' Benjamini-Hochberg adjusted p is below `purifyAlpha`, recomputes the score
#' contributions with the flagged items' responses left out of every person's
#' posterior and the ability coefficients re-estimated on the rest
#' (`exclude` in [scoreContributions()]), and retests the rest against that
#' anchor; flagged items are retested against the same anchor, each response
#' scored against the anchor posterior with its own likelihood added, in the
#' same pass. It repeats until the flagged set stops changing. Only the person side is
#' recomputed, so this needs the fit, not its score contributions, but no
#' refit.
#'
#' **Ability.** `parameters = "Ability"` tests the covariate as a predictor of
#' ability (on every dimension, or those in `dims`), with the ability mean
#' and the fit's existing person predictors projected out.
#'
#' @param fit A fit from [fitIRT()], or its [scoreContributions()].
#' @param covariates The covariates to test. Person-level: a data frame with
#'   the fit's id column (or `id`) and one column per covariate. Row-level: a
#'   vector or data frame with one row per row of the data passed to
#'   [fitIRT()] (a covariate can then vary within person, e.g. age at the
#'   time of the response).
#' @param parameters Which parameters to test: any of `"B"` (uniform DIF),
#'   `"A"` (every loading of the item), `"C"`, `"D"`, tested jointly; or
#'   `"Ability"`.
#' @param form `"linear"`, `"spline"` (natural cubic spline with `df` degrees
#'   of freedom), `"factor"`, or `"fluctuation"`. Default: `"factor"` for a
#'   factor, character or logical covariate or a numeric one with at most
#'   four distinct values, as model building treats them; `"linear"`
#'   otherwise.
#' @param by `"item"` for one test per item, `"all"` for one coefficient
#'   shared by every item, or a vector naming a group for each item (in the
#'   order of `fit$itemPars`) for coefficients shared within groups.
#' @param items Optional items to test, by label, as in the first column of
#'   `fit$itemPars` (default all).
#' @param df Degrees of freedom of the spline basis.
#' @param dims For `"Ability"`, the dimensions tested, by position: 1 to K,
#'   in the order of the columns of `fit$pars$Ability`, as the output names
#'   them (`Ability1`, `Ability2`, ...). Default all.
#' @param level `"auto"`, `"person"` or `"row"`; see `covariates`.
#' @param ngrid,trim,nsim Fluctuation tests: maximum number of breakpoints
#'   (blocks of persons in covariate order), the trimming fraction for
#'   `maxLM`, and the number of simulated null paths (increased tenfold
#'   automatically when a p-value lies near the first batch's resolution).
#' @param seed Optional seed for the simulated p-values.
#' @param minN Minimum number of responses for an item to be tested.
#' @param purify,purifyAlpha,purifyMaxIter Iterative purification against
#'   DIF contamination (see above), the adjusted-p threshold for flagging,
#'   and the maximum number of anchoring rounds. Item tests by item only.
#' @param purifyMinAnchor The fewest items purification may leave as anchors:
#'   a share of the tested items when below 1 (default .1), a count
#'   otherwise. When the flagged set would leave fewer, the items with the
#'   least evidence of DIF (largest p) are kept as anchors instead -- a
#'   rank-based constant anchor (Woods, 2009; Kopf, Zeileis & Strobl, 2015)
#'   -- and a warning of class `bigIRT_anchor_floor` says so. Purification
#'   that flags nearly every item would otherwise have nothing left to anchor
#'   on. It usually means the covariate's effect is not uniform
#'   over the items for a reason the model lacks, such as a dimension on
#'   which the groups differ more: in one dimension, a group difference
#'   specific to a subdomain makes that subdomain's items look easier and the
#'   rest harder.
#' @param information Which information the item tests use.
#'   `"expected"` (default): each response's score is exactly the score of
#'   the Bernoulli for that response given the person's other responses (with
#'   probability `ppred`), and this is that Bernoulli's Fisher information --
#'   the score's variance given the other responses, never negative. On a
#'   simulated thin item bank with no DIF (50 to 200 responses an item) it
#'   held the nominal rate for intercepts and discriminations alike.
#'   `"observed"`: each response's Louis information. A single response's can
#'   be negative, and on thin items the observed efficient information of a
#'   comparison the item cannot support (a discrimination split by a factor
#'   with few responses at one level) can collapse while the scores still
#'   vary; such a test is withheld (`p = NA`) when that information is below a
#'   fifth of the outer-product one (`info_ratio`). `"opg"`: the outer
#'   product of the scores, the classical choice for fluctuation tests, but
#'   liberal on thin items (7 to 12 per cent at a nominal 5 in the same
#'   simulation). The ability tests always use the observed information of
#'   the ability mean, which is not subject to these problems.
#' @param adjust,adjustDf `"auto"` (default) adds a covariate missing from
#'   the fit's ability model to it before testing, as a natural spline with
#'   `adjustDf` degrees of freedom (indicators for a factor or a covariate
#'   with few values), items held; `"none"` does not. Needs `fit` to be a
#'   fit; the result records it in `ability_adjusted`.
#' @param adjustMethod How the added covariate's coefficients and the
#'   residual ability SD are estimated. `"fast"` (default) holds the fit's own
#'   coefficients and takes Newton steps for the added ones -- a regression of
#'   the posterior means on the basis, corrected for their shrinkage -- with
#'   the residual SD by variance decomposition; a few quadrature passes. It
#'   needs a covariate constant within person and a one-dimensional model, and
#'   otherwise falls back to `"full"`: every coefficient and the SD
#'   re-estimated jointly to convergence, which can take dozens of passes
#'   over the data.
#' @param effects Report DIF effect sizes (parametric forms). Each response's
#'   score is the score of a Bernoulli given the person's other responses, so
#'   the derivative of its predicted probability in the item's parameters is
#'   exact; applied to the one-step DIF estimate it gives the response's
#'   first-order change in the probability of a correct answer at the
#'   person's own ability. These are averaged per item (`effects`) and, with
#'   `purify` and a person-level covariate, summed per person over the
#'   flagged items they answered (`dtf`).
#' @param nodes,cores Passed to [scoreContributions()] when `fit` is a fit.
#' @param contributions Optional: `scoreContributions(fit)` already computed,
#'   with the default `nodes` and no `exclude`, to use instead of computing
#'   them again when `fit` is passed for `purify` or `adjust`. On large data
#'   that pass is the cost of a test. Contributions from another fit are
#'   refused.
#'
#' @return An object of class `bigIRT_scoretest`: a list with `tests`, a
#'   data.table with one row per covariate and item (or group): the number of
#'   responses `n`, the statistic(s), degrees of freedom and p-values (with
#'   `purify`, also whether the item ended as an `anchor` and the `stage` its
#'   test comes from), with
#'   Benjamini-Hochberg (`p_fdr`) and Holm (`p_holm`) adjustments within each
#'   covariate; and, for the parametric forms, `coefficients`, a data.table of
#'   one-step estimates (`estimate`), standard errors and z values per tested
#'   parameter and basis column; and, when a covariate was added to the
#'   ability model (`adjust`), `adjustment`: its basis terms' estimated
#'   coefficients, the re-estimated ability SD against the fit's, and the
#'   iterations taken and whether they converged (a warning is given if not).
#'   With `effects`: `effects`, per item and contrast (a factor level against
#'   the reference level; a continuous covariate's 90th against its 10th
#'   percentile over responses), the mean change in the probability of a
#'   correct answer over the item's responses at equal ability, signed (`dP`)
#'   and unsigned (`dP_abs`), first-order in the DIF estimate. They are
#'   relative to the scale the other items set: with `purify`, the anchors;
#'   without, all items, which absorb any net DIF into the estimated impact.
#'   With `purify` and a person-level covariate (one-dimensional models), also
#'   `dtf`, the test-level effect of the flagged items per level or covariate
#'   quintile, relative to the reference group (the reference level, or the
#'   middle quintile): the mean change in a person's expected number correct
#'   over the items they answered (`dT_flagged`), and the ability shift that
#'   would change their expected score as much (`dtheta_flagged`) -- the bias
#'   DIF puts into a person's ability estimate when scored with these item
#'   parameters, to first order. Without anchors there is no test-level
#'   effect to report: with the covariate's ability effect estimated freely,
#'   the DIF effects of all items sum to about zero for each group.
#'
#' @seealso [scoreContributions()]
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
#' ## One test per item of whether its intercept differs by group.
#' scoreTest(fit, covariates = unique(d[c("id", "group")]), parameters = "B")
#' @export
scoreTest <- function(fit, covariates, parameters = "B",
  form = c("auto", "linear", "spline", "factor", "fluctuation"),
  by = "item", items = NULL, df = 3L, dims = NULL,
  level = c("auto", "person", "row"),
  ngrid = 50L, trim = 0.1, nsim = 1000L, seed = NULL, minN = 20L,
  purify = FALSE, purifyAlpha = 0.05, purifyMaxIter = 5L, purifyMinAnchor = 0.1,
  information = c("expected", "observed", "opg"),
  adjust = c("auto", "none"), adjustDf = 3L, adjustMethod = c("fast", "full"),
  effects = TRUE, nodes = NULL, cores = 1L, contributions = NULL){
  bigIRT_local_threads(cores)
  bigIRT_check_options()
  information <- match.arg(information); adjust <- match.arg(adjust)
  adjustMethod <- match.arg(adjustMethod)
  form <- match.arg(form); level <- match.arg(level)
  if(isTRUE(purify) && !inherits(fit, "bigIRT_fit"))
    stop("purify needs the fit itself, to recompute the person side; pass the fit, not its scores.")
  if(isTRUE(purify) && !identical(by, "item")) stop("purify works with by = \"item\".")
  if(!is.null(contributions) && inherits(fit, "bigIRT_fit")) bigIRT_score_check_contributions(contributions, fit, nodes)
  sc <- if(inherits(fit, "bigIRT_scores")) fit else contributions %||% scoreContributions(fit, nodes = nodes, cores = cores)
  if(!is.null(items) && anyNA(m <- match(as.character(items), sc$item_labels)))
    stop("Unknown items: ", paste(utils::head(items[is.na(m)], 10), collapse = ", "),
      ". `items` takes item labels, as in the first column of fit$itemPars.", call. = FALSE)
  if(!is.null(dims) && (anyNA(dims) || any(!dims %in% seq_len(sc$K))))
    stop("`dims` takes positions 1 to ", sc$K, ", the order of the fit's ability columns.",
      call. = FALSE)
  if(!any(grepl("^I\\.", names(sc$rows))))
    stop("These score contributions carry no information; recompute with information = TRUE.")
  bigIRT_local_seed(seed)
  cv <- bigIRT_score_covariates(sc, covariates, level)
  ability <- identical(parameters, "Ability") || identical(parameters, "ability")
  res <- list(); coefs <- list(); adjs <- list(); effl <- list(); ownl <- list()
  for(v in names(cv$values)){
    zall <- cv$values[[v]]
    f_v <- form
    if(f_v == "auto") f_v <- if(bigIRT_is_categorical(zall)) "factor" else "linear"
    if(ability){
      out <- bigIRT_score_test_ability(sc, zall, cv$level, f_v, df, dims, ngrid, trim, nsim)
    } else {
      ## A covariate the ability model lacks: add a flexible basis of it to the
      ## ability regression, the items held, and score under that model.
      adj <- identical(adjust, "auto") && inherits(fit, "bigIRT_fit") && !(v %in% sc$person_preds)
      Badj <- if(adj) bigIRT_score_adjust_basis(zall, cv$level, sc, adjustDf, v) else NULL
      if(adj && is.null(Badj)) adj <- FALSE
      in_model <- v %in% sc$person_preds
      if(adj && identical(cv$level, "person") && bigIRT_score_in_span(Badj, sc)){
        adj <- FALSE; Badj <- NULL; in_model <- TRUE
      }
      scv <- if(adj) bigIRT_score_compute(fit, nodes = nodes, cores = cores, add_preds = Badj,
        adjust_method = adjustMethod) else sc
      if(adj){
        if(!isTRUE(scv$refit_converged))
          warning(sprintf("Adding %s to the ability model did not converge in %d iterations; its tests may be miscalibrated.",
            v, scv$refit_iter), call. = FALSE)
        ab <- scv$ability_beta[, scv$adjusted, drop = FALSE]
        adjs[[v]] <- data.table::data.table(covariate = v, term = rep(colnames(ab), each = nrow(ab)),
          dim = rep(seq_len(nrow(ab)), ncol(ab)), estimate = as.numeric(ab),
          ability_sd = scv$ability_sd[rep(seq_len(nrow(ab)), ncol(ab))],
          fit_ability_sd = sc$ability_sd[rep(seq_len(nrow(ab)), ncol(ab))],
          method = scv$adjust_method, iterations = scv$refit_iter, converged = scv$refit_converged)
      }
      if(!adj && cv$level == "person" && !in_model)
        bigIRT_score_impact_check(sc, zall, v)
      out <- bigIRT_score_test_items(scv, zall, cv$level, parameters, f_v, by, items, df,
        ngrid, trim, nsim, minN, information, effects = effects)
      persons_anchor <- NULL
      if(isTRUE(purify) && !is.null(out)){
        pu <- bigIRT_score_purify(fit, out, zall, cv$level, parameters, f_v, items, df,
          ngrid, trim, nsim, minN, purifyAlpha, purifyMaxIter, nodes, cores, information,
          add_preds = Badj, effects = effects, min_anchor = purifyMinAnchor)
        if(isTRUE(pu$anchor_floor))
          warning(warningCondition(sprintf(paste0("Purification along '%s' flagged nearly every item; the %d ",
            "with the least evidence of DIF were kept as anchors. DIF along '%s' is then barely identified, ",
            "which usually means the model lacks something the covariate's effect differs on, such as a ",
            "dimension."), v, pu$n_anchor, v), class = "bigIRT_anchor_floor"))
        ## Effects relative to the anchors when anything was flagged; with
        ## nothing flagged every item is an anchor and the first stage stands.
        if(!is.null(pu$effects)){ out$effects <- pu$effects; out$own <- pu$own }
        persons_anchor <- pu$persons_anchor %||% scv$persons
        out$tests <- pu$tests; out$coefficients <- pu$coefficients
      }
      if(!is.null(out$effects)){
        effl[[v]] <- out$effects[, covariate := v]
        ownl[[v]] <- list(own = out$own, zall = zall, level = cv$level, form = f_v,
          persons_all = scv$persons, persons_anchor = persons_anchor)
      }
      if(!is.null(out)) out$tests[, ability_adjusted := adj]
    }
    if(is.null(out)) next
    out$tests[, covariate := v]
    if(!is.null(out$coefficients)) out$coefficients[, covariate := v]
    res[[v]] <- out$tests; coefs[[v]] <- out$coefficients
  }
  tests <- data.table::rbindlist(res, fill = TRUE)
  if(nrow(tests)){
    pcol <- intersect(c("p", "p_DM"), names(tests))[1]
    tests[, p_fdr := stats::p.adjust(get(pcol), "BH"), by = covariate]
    tests[, p_holm := stats::p.adjust(get(pcol), "holm"), by = covariate]
    data.table::setcolorder(tests, c("covariate", setdiff(names(tests), "covariate")))
  }
  coefficients <- data.table::rbindlist(coefs, fill = TRUE)
  if(nrow(coefficients))
    data.table::setcolorder(coefficients, c("covariate", setdiff(names(coefficients), "covariate")))
  eff <- if(length(effl)) data.table::rbindlist(effl) else NULL
  if(!is.null(eff)) data.table::setcolorder(eff, c("covariate", setdiff(names(eff), "covariate")))
  dtf <- data.table::rbindlist(lapply(names(ownl), function(v){
    o <- ownl[[v]]
    flagged <- bigIRT_score_dtf_flagged(tests, v, purifyAlpha)
    d <- bigIRT_score_dtf(o$own, o$zall, o$level, o$form, flagged, o$persons_all, o$persons_anchor)
    if(!is.null(d)) d[, covariate := v]
    d
  }), fill = TRUE)
  if(nrow(dtf)) data.table::setcolorder(dtf, c("covariate", setdiff(names(dtf), "covariate")))
  structure(list(tests = tests, coefficients = if(nrow(coefficients)) coefficients else NULL,
    adjustment = if(length(adjs)) data.table::rbindlist(adjs) else NULL,
    effects = eff, dtf = if(nrow(dtf)) dtf else NULL,
    parameters = parameters, rule = sc$rule),
    class = "bigIRT_scoretest")
}

## Test-level DIF effects for a person-level covariate, which need anchors.
## With the covariate's ability effect estimated freely, its score equation
## makes the DIF effects of all items sum to about zero for each group: net
## DIF is absorbed into the estimated impact (simulated: +0.43 expected
## correct answers of true DIF read as -0.06). So they come from the anchored
## stage of `purify`, over the flagged items: per group, relative to the
## reference group (a factor's reference level; for a continuous covariate
## the middle quintile), the mean change in a person's expected number
## correct (`dT_flagged`; simulated .437 against a true .426) and the ability
## shift that would change their expected score on all their items as much
## (`dtheta_flagged`): the bias DIF puts into a person's ability estimate
## when scored with these item parameters, as in a calibrated bank
## (simulated .074 against a true .080). It is not the bias in the fit's own
## group gap, which also moves with the item parameters the DIF items
## contaminated (.10 in the same simulations); re-estimating the ability side
## on the anchors with the items held recovered under half of that, because
## the anchors' own parameters carry part of it, and is not reported. One-
## dimensional models.
## The items whose DIF the test-functioning summary adds up: after
## purification, exactly those it did not keep as anchors (the anchor floor
## can keep an item whose adjusted p is small); otherwise those below
## `purifyAlpha`.
bigIRT_score_dtf_flagged <- function(tests, v, alpha){
  if(!nrow(tests) || !"item" %in% names(tests)) return(character(0))
  t <- tests[tests$covariate == v, ]
  if("anchor" %in% names(t)) return(as.character(t$item[!is.na(t$anchor) & !t$anchor]))
  as.character(t$item[!is.na(t$p_fdr) & t$p_fdr < alpha])
}

bigIRT_score_dtf <- function(own, zall, zlevel, form, flagged, persons_all, persons_anchor){
  if(!identical(zlevel, "person") || is.null(persons_anchor) || is.null(own) || !nrow(own) ||
    all(is.na(own$dpdtheta))) return(NULL)
  N <- nrow(persons_anchor)
  zp <- zall[seq_len(N)]
  grp <- if(form == "factor") factor(zp) else {
    q <- unique(stats::quantile(as.numeric(zp), 0:5 / 5, na.rm = TRUE))
    cut(as.numeric(zp), q, include.lowest = TRUE)
  }
  ref <- if(form == "factor") levels(grp)[1] else levels(grp)[ceiling(nlevels(grp) / 2)]
  per <- own[, list(items = .N, dT = sum(dP[Item %in% flagged]), slope = sum(dpdtheta)), by = person]
  pg <- grp[per$person]
  ft <- tapply(per$dT, pg, mean); fth <- tapply(per$dT / per$slope, pg, mean)
  ni <- tapply(per$items, pg, mean)
  data.table::data.table(group = levels(grp), reference = levels(grp) == ref,
    persons = as.integer(table(grp)), items = as.numeric(ni[levels(grp)]),
    flagged_items = length(flagged),
    dT_flagged = as.numeric(ft[levels(grp)] - ft[[ref]]),
    dtheta_flagged = as.numeric(fth[levels(grp)] - fth[[ref]]))
}

#' @export
print.bigIRT_scoretest <- function(x, n = 10L, ...){
  t <- x$tests
  cat(sprintf("Score tests of %s: %d tests, rule %s\n",
    paste(x$parameters, collapse = "+"), nrow(t), x$rule))
  if(!nrow(t)) return(invisible(x))
  pcol <- intersect(c("p", "p_DM"), names(t))[1]
  for(v in unique(t$covariate)){
    tv <- t[covariate == v]
    cat(sprintf("  %s: %d of %d at p < .05 (%d after FDR); smallest p %.3g\n", v,
      sum(tv[[pcol]] < .05, na.rm = TRUE), nrow(tv), sum(tv$p_fdr < .05, na.rm = TRUE),
      suppressWarnings(min(tv[[pcol]], na.rm = TRUE))))
    av <- x$adjustment[x$adjustment$covariate == v]
    if(!is.null(av) && nrow(av))
      cat(sprintf("    added to the ability model after the fit: %d terms, ability SD %s (fit: %s), %s, %d %s%s\n",
        data.table::uniqueN(av$term), paste(sprintf("%.3f", unique(av$ability_sd)), collapse = ", "),
        paste(sprintf("%.3f", unique(av$fit_ability_sd)), collapse = ", "), av$method[1], av$iterations[1],
        if(identical(av$method[1], "fast")) "steps" else "passes",
        if(isTRUE(av$converged[1])) "" else ", NOT converged"))
  }
  o <- order(t[[pcol]])
  print(utils::head(t[o], n))
  invisible(x)
}

## Iterative purification: flag, anchor on the rest (person posteriors and
## ability coefficients from unflagged items only), retest the rest, repeat.
bigIRT_score_purify <- function(fit, out, zall, zlevel, parameters, form, items, df,
  ngrid, trim, nsim, minN, alpha, maxit, nodes, cores, information = "observed",
  add_preds = NULL, effects = FALSE, min_anchor = 0.1){
  oA <- NULL; scA <- NULL; anchored_on <- character(0)
  pcol <- if(form == "fluctuation") "p_DM" else "p"
  tst <- data.table::copy(out$tests); cf <- out$coefficients
  tst[, `:=`(anchor = TRUE, stage = 1L)]
  ## An anchor floor. Purification that flags (nearly) every item has nothing
  ## left to anchor on: every person's posterior would be the prior, and the
  ## score setup would stop ("leaves no responses"). On a simulated bank where
  ## a group gap lives in one of three subdomains, a one-dimensional screen
  ## flags that many in a third of replications, and improveModel, whose
  ## screens catch errors, would read the stop as no DIF candidates. So the
  ## items with the least evidence of DIF stay anchors (a rank-based constant
  ## anchor), and the caller is told (`anchor_floor`).
  floor_hit <- FALSE; n_anchor <- NA_integer_
  flag_of <- function(t){
    ok <- !is.na(t[[pcol]])
    fl <- t$item[ok & stats::p.adjust(t[[pcol]], "BH") < alpha]
    tested <- t$item[ok]
    need <- if(min_anchor < 1) max(1L, as.integer(ceiling(min_anchor * length(tested)))) else
      min(length(tested), as.integer(min_anchor))
    if(!length(fl) || length(setdiff(tested, fl)) >= need) return(fl)
    floor_hit <<- TRUE; n_anchor <<- need
    keep <- tested[order(t[[pcol]][ok], decreasing = TRUE)][seq_len(need)]
    setdiff(fl, keep)
  }
  flagged <- flag_of(tst)
  tst[item %in% flagged, anchor := FALSE]
  all_items <- if(is.null(items)) unique(tst$item) else as.character(items)
  it <- 0L
  while(length(flagged) && it < maxit){
    it <- it + 1L
    ## One pass: every person's posterior and the ability coefficients from
    ## the unflagged items; the unflagged items scored as usual against it,
    ## and each flagged item's responses scored against the same anchor with
    ## their own likelihood added (held-out rows, src/agq_backend.cpp).
    scA_new <- bigIRT_score_compute(fit, nodes = nodes, cores = cores, exclude = flagged, refit = TRUE,
      add_preds = add_preds)
    oA_new <- bigIRT_score_test_items(scA_new, zall, zlevel, parameters, form, "item", all_items, df,
      ngrid, trim, nsim, minN, information, effects = effects)
    if(is.null(oA_new)) break
    oA <- oA_new; scA <- scA_new; anchored_on <- flagged
    new_t <- oA$tests
    new_t[, stage := it + 1L]
    new_flag <- flag_of(new_t)
    new_t[, anchor := !(item %in% new_flag)]
    tst <- new_t
    if(!is.null(cf)) cf <- oA$coefficients
    if(setequal(new_flag, flagged)) break
    flagged <- new_flag
  }
  ## The last anchored stage: its effects are relative to the anchors, and its
  ## persons carry the ability side estimated on the anchors alone.
  list(tests = tst, coefficients = cf, effects = oA$effects, own = oA$own,
    persons_anchor = scA$persons, anchored_on = anchored_on, anchor_floor = floor_hit, n_anchor = n_anchor)
}

## The basis a covariate enters the ability regression with when `adjust`
## adds it after the fit: natural spline with `df` degrees of freedom, or
## treatment indicators for a factor (or a numeric covariate with few values),
## centred, so it moves groups relative to one another and not the whole
## scale the held item parameters were estimated on. Built on the persons for
## a person-level covariate (knots from the person distribution), on the
## responses for a response-level one, and returned one row per training
## response in the order of the score contributions' rows. Missing values
## enter at the centre.
## Is an added person-level basis already in the span of the fit's person
## predictors? Matching by name misses a covariate passed under another name
## (`gender` for the fit's `gender1`), and adding it again puts a redundant
## term in the ability model, which more than doubles the time of a purified
## screen on Mindsteps (1,222 s against 494 s).
bigIRT_score_in_span <- function(B, sc, tol = 1e-8){
  PM <- sc$person_pred_means
  if(is.null(PM) || !length(PM)) return(FALSE)
  R <- sc$rows
  sm <- rowsum(as.matrix(B), R$person, reorder = TRUE); ii <- as.integer(rownames(sm))
  Bp <- sm / tabulate(R$person, nrow(sc$persons))[ii]
  X <- cbind(1, as.matrix(PM)[ii, , drop = FALSE])
  res <- as.matrix(stats::lm.fit(X, Bp)$residuals)
  tot <- colSums(scale(Bp, scale = FALSE)^2)
  all(colSums(res^2) <= tol * pmax(tot, .Machine$double.eps))
}

bigIRT_score_adjust_basis <- function(zall, level, sc, df, v){
  ## Indicators where a spline with `df` degrees of freedom has too few
  ## values to work with (at the default df, the package's usual rule).
  if(bigIRT_is_categorical(zall, few = df + 1L)){
    B <- bigIRT_covariate_basis(zall, "factor")
    if(is.null(B)) return(NULL)
  } else {
    if(sum(!is.na(zall)) < 3L) return(NULL)
    B <- bigIRT_covariate_basis(zall, "spline", df)
  }
  idx <- if(identical(level, "person")) sc$rows$person else sc$rows$row
  B <- B[idx, , drop = FALSE]
  w <- if(identical(level, "person")) 1 / tabulate(idx, length(zall))[idx] else rep(1, length(idx))
  for(j in seq_len(ncol(B))){
    ok <- !is.na(B[, j])
    B[, j] <- B[, j] - sum(B[ok, j] * w[ok]) / sum(w[ok])
    B[!ok, j] <- 0
  }
  colnames(B) <- paste0(v, ".adj", seq_len(ncol(B)))
  B
}

## Warn when a person-level covariate tested for DIF is related to ability but
## absent from the ability model: its impact would be read as DIF.
bigIRT_score_impact_check <- function(sc, z, v){
  ok <- !is.na(z)
  form <- if(bigIRT_is_categorical(z)) "factor" else "linear"
  a <- tryCatch(bigIRT_score_test_ability(sc, z, "person", form, 3L, NULL, 50L, .1, 0L),
    error = function(e) NULL)
  if(is.null(a) || !nrow(a$tests)) return(invisible(NULL))
  if(isTRUE(min(a$tests$p, na.rm = TRUE) < 0.01))
    warning("Covariate '", v, "' is related to ability (score test p = ",
      format.pval(min(a$tests$p), digits = 2), ") but is not in the fitted ability model. ",
      "Its impact will appear as DIF in every item. Refit with it in `personPreds` ",
      "(as a factor, or a spline basis for a nonlinear relation) and test again.",
      call. = FALSE)
  invisible(NULL)
}

bigIRT_score_test_items <- function(sc, zall, zlevel, parameters, form, by, items, df,
  ngrid, trim, nsim, minN, information = "observed", effects = FALSE){
  R <- sc$rows
  slots <- names(sc$slots)
  pmap <- list(B = "B", A = grep("^A[0-9]*$", slots, value = TRUE), C = "C", D = "D")
  bad <- setdiff(parameters, names(pmap))
  if(length(bad)) stop("Unknown parameters: ", paste(bad, collapse = ", "))
  test_names <- unlist(pmap[parameters], use.names = FALSE)
  test_names <- intersect(test_names, slots)
  if(!length(test_names)) stop("None of the tested parameters is free in this fit.")
  z <- if(zlevel == "person") zall[R$person] else zall[R$row]
  keep <- !is.na(z)
  ni <- length(sc$item_labels)
  grp <- if(identical(by, "item")) sc$item_labels else if(identical(by, "all"))
    rep("all", ni) else {
      if(length(by) != ni) stop("`by` must be \"item\", \"all\", or one group label per item.")
      as.character(by)
    }
  if(!is.null(items)) keep <- keep & R$Item %in% as.character(items)
  R <- R[keep]; z <- z[keep]
  if(!nrow(R)) return(NULL)
  S <- as.matrix(R[, slots, with = FALSE])
  info_cols <- character(0)
  for(b in seq_along(slots)) for(a in seq_len(b)) info_cols <- c(info_cols, paste0("I.", slots[a], ".", slots[b]))
  info_opg <- bigIRT_score_opg(S)
  info <- switch(information,
    opg = info_opg,
    expected = {
      if(is.null(R$ppred)) stop("These score contributions predate `ppred`; recompute them.")
      ## (bigIRT_score_expected_info, on the outer product already formed.)
      info_opg * (R$ppred * (1 - R$ppred) / (R$y - R$ppred)^2)
    },
    as.matrix(R[, info_cols, with = FALSE]))
  G <- if(form == "fluctuation") NULL else bigIRT_score_basis(z, form, df)
  if(form != "fluctuation" && is.null(G)) return(NULL)
  free <- sc$item_free
  units <- split(seq_len(nrow(R)), grp[R$item])
  tests <- list(); coefs <- list(); effs <- list()
  ## Effect contrasts: a factor's levels against its reference; a continuous
  ## covariate's 90th against its 10th percentile (over responses), and each
  ## response against the median.
  effects <- isTRUE(effects) && form != "fluctuation" && !is.null(R$ppred)
  if(effects){
    own_dP <- rep(NA_real_, nrow(R))
    if(form != "factor"){
      at <- attr(G, "at"); qz <- stats::quantile(as.numeric(z), c(.1, .5, .9), names = FALSE)
      qlab <- "90th vs 10th percentile"
      ## A covariate concentrated on one value -- a 0/1 indicator that is
      ## rarely 1, such as a repeated attempt -- has equal 10th and 90th
      ## percentiles, which would make the contrast zero for every item, so no
      ## DIF along it could pass an effect floor. Its range is used instead.
      if(qz[3] == qz[1]){
        qz[c(1, 3)] <- range(as.numeric(z), na.rm = TRUE); qlab <- "maximum vs minimum"
      }
      dg <- at(qz[3]) - at(qz[1]); g_med <- as.numeric(at(qz[2]))
    }
  }
  for(g in names(units)){
    u <- units[[g]]
    if(length(u) < minN) next
    its <- sort(unique(R$item[u]))
    if(form == "fluctuation"){
      if(length(its) > 1L) stop("Fluctuation tests are per item; use by = \"item\".")
      j <- its
      nuis <- which(free[j, ])
      test <- match(test_names, slots); test <- test[test %in% nuis]
      if(!length(test)) next
      fl <- bigIRT_score_fluct(z[u], S[u, , drop = FALSE], info[u, , drop = FALSE],
        matrix(1, length(u), 1), test, nuis, ngrid, trim, nsim)
      if(is.null(fl)) next
      tests[[g]] <- data.table::data.table(item = g, parameters = paste(slots[test], collapse = "+"),
        n = fl$n, blocks = fl$blocks,
        DM = fl$stat[["DM"]], p_DM = fl$p[["DM"]], p_DM_bb = fl$p_bb,
        CvM = fl$stat[["CvM"]], p_CvM = fl$p[["CvM"]],
        maxLM = fl$stat[["maxLM"]], p_maxLM = fl$p[["maxLM"]])
      next
    }
    ## Parametric: sum the C(alpha) pieces over the group's items, each item
    ## projecting out its own free slots.
    Us <- 0; V <- 0; Vo <- 0; tests_ok <- TRUE; test_used <- NULL
    ## Each item's rows, split once: finding them by scanning the group per
    ## item is quadratic, which on a shared coefficient over a 15,000-item
    ## bank (20 million rows) takes hours.
    by_item <- split(u, R$item[u])
    for(j in its){
      uj <- by_item[[as.character(j)]]
      nuis <- which(free[j, ])
      test <- match(test_names, slots); test <- test[test %in% nuis]
      if(!length(test)){ next }
      if(!is.null(test_used) && !identical(test_used, test)){ tests_ok <- FALSE; break }
      test_used <- test
      pc <- bigIRT_score_lm_pieces(G[uj, , drop = FALSE], matrix(1, length(uj), 1),
        S[uj, , drop = FALSE], info[uj, , drop = FALSE], test, nuis, persons = R$person[uj])
      Us <- Us + pc$Ustar; V <- V + pc$V
      Vo <- Vo + bigIRT_score_lm_pieces(G[uj, , drop = FALSE], matrix(1, length(uj), 1),
        S[uj, , drop = FALSE], info_opg[uj, , drop = FALSE], test, nuis, persons = R$person[uj])$V
    }
    if(!tests_ok || is.null(test_used)) next
    pv <- bigIRT_score_pinv(V)
    lm <- as.numeric(crossprod(Us, pv$inv %*% Us))
    est <- as.numeric(pv$inv %*% Us)
    se <- sqrt(pmax(diag(pv$inv), 0))
    ## Is the efficient information determined? A single response's observed
    ## information can be negative (its posterior variance exceeds its
    ## curvature), so on a thin item -- a discrimination split by a factor
    ## with few responses at one level, say -- the observed efficient
    ## information can collapse while the scores still vary, and the statistic
    ## explodes. Measured on 35 responses: 0.0007 observed against 0.46 from
    ## the outer product, LM 1257. Below a fifth of the outer-product value
    ## the comparison is reported as not determinable rather than tested.
    ro <- bigIRT_score_pinv(Vo)$root
    ratio <- if(all(ro == 0)) NA_real_ else
      min(eigen(ro %*% ((V + t(V)) / 2) %*% ro, symmetric = TRUE, only.values = TRUE)$values[seq_len(max(1L, bigIRT_score_pinv(Vo)$rank))])
    determined <- pv$rank > 0L && (!identical(information, "observed") || isTRUE(ratio >= 0.2))
    if(!determined){ lm <- NA_real_; est[] <- NA_real_; se[] <- NA_real_ }
    tests[[g]] <- data.table::data.table(item = g, parameters = paste(slots[test_used], collapse = "+"),
      form = form, n = length(u), LM = lm, df = pv$rank,
      p = if(determined) stats::pchisq(lm, pv$rank, lower.tail = FALSE) else NA_real_,
      info_ratio = ratio)
    coefs[[g]] <- data.table::data.table(item = g,
      parameter = rep(slots[test_used], each = ncol(G)),
      term = rep(colnames(G), times = length(test_used)),
      estimate = est, se = se, z = est / se)
    ## Effects on the probability scale. A response's score is the score of a
    ## Bernoulli with probability ppred given the person's other responses, so
    ## ppred's derivative in each tested slot is exactly
    ## s ppred (1 - ppred) / (y - ppred); applied to the one-step DIF
    ## estimate it is that response's first-order change in the probability
    ## of a correct answer, at the person's own ability.
    if(effects && determined){
      pp <- R$ppred[u]
      dPs <- S[u, test_used, drop = FALSE] * (pp * (1 - pp) / (R$y[u] - pp))
      E <- matrix(est, ncol(G), length(test_used))
      Gu <- G[u, , drop = FALSE]
      if(form == "factor"){
        for(l in seq_len(ncol(G))){
          rl <- Gu[, l] == 1
          if(!any(rl)) next
          d <- as.numeric(dPs[rl, , drop = FALSE] %*% E[l, ])
          effs[[length(effs) + 1L]] <- data.table::data.table(item = g,
            contrast = paste(colnames(G)[l], "vs reference"), n = sum(rl), dP = mean(d), dP_abs = mean(abs(d)))
        }
        own_dP[u] <- rowSums(dPs * (Gu %*% E))
      } else {
        d <- as.numeric(dPs %*% as.numeric(dg %*% E))
        effs[[length(effs) + 1L]] <- data.table::data.table(item = g,
          contrast = sprintf("%.3g vs %.3g (%s)", qz[3], qz[1], qlab),
          n = length(u), dP = mean(d), dP_abs = mean(abs(d)))
        own_dP[u] <- rowSums(dPs * (sweep(Gu, 2, g_med) %*% E))
      }
    }
  }
  if(!length(tests)) return(NULL)
  out <- list(tests = data.table::rbindlist(tests, fill = TRUE),
    coefficients = if(length(coefs)) data.table::rbindlist(coefs) else NULL)
  if(effects && length(effs)){
    out$effects <- data.table::rbindlist(effs)
    out$own <- data.table::data.table(person = R$person, Item = R$Item, dP = own_dP,
      dpdtheta = if(!is.null(R$dpdtheta)) R$dpdtheta else NA_real_)[!is.na(dP)]
  }
  if(!identical(by, "item")){
    data.table::setnames(out$tests, "item", "group")
    if(!is.null(out$coefficients)) data.table::setnames(out$coefficients, "item", "group")
  }
  out
}

bigIRT_score_test_ability <- function(sc, zall, zlevel, form, df, dims, ngrid, trim, nsim){
  P <- sc$persons; K <- sc$K
  dn <- if(K == 1L) "" else as.character(seq_len(K))
  z <- zall
  if(zlevel == "row"){
    ## One value per person: the person's mean over their responses.
    R <- sc$rows
    if(is.factor(z) || is.character(z) || is.logical(z)){
      zr <- z[R$row]
      first <- !duplicated(R$person)
      z <- rep(NA, nrow(P)); z[R$person[first]] <- as.character(zr[first])
    } else {
      ## rowsum() has one entry per person with rows; the count has to be
      ## taken over the same persons. A count over every person would recycle
      ## as soon as any person has no rows (a whole-person holdout).
      zr <- as.numeric(z[R$row])
      present <- sort(unique(R$person))
      zz <- rowsum(zr, R$person, reorder = TRUE)[, 1] / tabulate(R$person, nrow(P))[present]
      z <- rep(NA_real_, nrow(P)); z[present] <- zz
    }
  }
  keep <- !is.na(z)
  S <- as.matrix(P[keep, paste0("mu", dn), with = FALSE])
  info_cols <- character(0)
  for(l in seq_len(K)) for(k in seq_len(l)) info_cols <- c(info_cols, paste0("Imu.", k, ".", l))
  info <- as.matrix(P[keep, info_cols, with = FALSE])
  ## Nuisance: the ability mean and any person predictors already in the fit,
  ## each predictor's coefficients as the fit has them (shared across
  ## dimensions or held at zero by abilityBetaMap).
  Nb <- matrix(1, sum(keep), 1)
  if(!is.null(sc$person_pred_means) && length(sc$person_preds))
    Nb <- cbind(Nb, as.matrix(sc$person_pred_means)[keep, , drop = FALSE])
  ntrans <- bigIRT_score_nuis_map(sc$ability_beta_map, K, ncol(Nb) - 1L)
  test <- if(is.null(dims)) seq_len(K) else as.integer(dims)
  nuis <- seq_len(K)
  if(form == "fluctuation"){
    fl <- bigIRT_score_fluct(as.numeric(z[keep]), S, info, Nb, test, nuis, ngrid, trim, max(nsim, 1L), ntrans = ntrans)
    if(is.null(fl)) return(NULL)
    return(list(tests = data.table::data.table(item = "Ability", parameters = "Ability",
      n = fl$n, blocks = fl$blocks, DM = fl$stat[["DM"]], p_DM = fl$p[["DM"]], p_DM_bb = fl$p_bb,
      CvM = fl$stat[["CvM"]], p_CvM = fl$p[["CvM"]], maxLM = fl$stat[["maxLM"]],
      p_maxLM = fl$p[["maxLM"]]), coefficients = NULL))
  }
  G <- bigIRT_score_basis(z[keep], form, df)
  if(is.null(G)) return(NULL)
  pc <- bigIRT_score_lm_pieces(G, Nb, S, info, test, nuis, ntrans = ntrans)
  pv <- bigIRT_score_pinv(pc$V)
  lm <- as.numeric(crossprod(pc$Ustar, pv$inv %*% pc$Ustar))
  est <- as.numeric(pv$inv %*% pc$Ustar); se <- sqrt(pmax(diag(pv$inv), 0))
  list(tests = data.table::data.table(item = "Ability", parameters = "Ability", form = form,
    n = sum(keep), LM = lm, df = pv$rank, p = stats::pchisq(lm, pv$rank, lower.tail = FALSE)),
    coefficients = data.table::data.table(item = "Ability",
      parameter = rep(paste0("Ability", dn[test]), each = ncol(G)),
      term = rep(colnames(G), times = length(test)), estimate = est, se = se, z = est / se))
}
