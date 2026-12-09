## Model modification from score tests.
##
## Candidate changes to a fitted model are tested at the fit, without fitting
## the alternative: DIF on item intercepts or slopes along person or response
## covariates (scoreTest), covariates of ability (scoreTest, "Ability"),
## per-item lower and upper asymptotes, and group dimensions shared by sets of
## items. improveModel() refits the promising ones and keeps a change only if
## the held-out persons' marginal likelihood improves.

## Each person's score in a shared group-effect variance tau^2 at zero, per
## candidate item set: 1/2 E[(sum g)^2 + sum h] over the person's posterior,
## g and h the set's rows' first and second derivatives in their linear
## predictors (src/agq_backend.cpp). `set_of_item` gives each item index its
## set (1..G, 0 for none). Returns an N x G matrix.
bigIRT_modify_vc_scores <- function(fit, set_of_item, cores = 1L, nodes = NULL, st = NULL, rule = NULL){
  if(is.null(st)) st <- bigIRT_score_setup(fit, cores = cores)
  if(is.null(rule)) rule <- bigIRT_score_rule(fit, st$K, nodes)
  G <- max(0L, as.integer(set_of_item))
  if(G < 1L) return(matrix(0, st$N, 0))
  aq <- bigIRT_score_agq(st, rule, vc_group = as.integer(set_of_item)[st$rc$items], vc_n = G)
  aq$vc_scores
}

#' Held-out marginal log-likelihood, per held-out person
#'
#' The marginal log-likelihood of the persons a fit held out entirely (none
#' of their responses in `trainingRows`), each over all of their responses,
#' at the fitted parameters: the criterion [improveModel()] uses to compare
#' models. It integrates each person's ability by the fit's quadrature rule
#' around their posterior mode, and includes the ability prior's normalising
#' constant, so models with different numbers of dimensions or ability
#' variances compare correctly.
#'
#' @param fit A fit from [fitIRT()] with whole persons held out of
#'   `trainingRows`.
#' @param cores,nodes As for [scoreContributions()].
#' @return A list: `loglik`, `persons`, `responses`, and `by_person` (each
#'   held-out person's log-likelihood, named by id); `NULL` when no person
#'   was held out entirely.
#' @family held-out evaluation
#' @examples
#' set.seed(1)
#' sim <- simIRT(Nsubs = 300, Nitems = 15, NitemsAnswered = 15, ASD = .2, BSD = 1,
#'   logitCMean = -20, logitCSD = 0)
#' train <- which(sim$dat$id > 60)
#' fit <- fitIRT(sim$dat, pl = 2, trainingRows = train, cores = 1, verbose = 0)
#' h <- heldoutPersonLogLik(fit)
#' head(h$by_person)
#' @export
heldoutPersonLogLik <- function(fit, cores = 1L, nodes = NULL){
  bigIRT_local_threads(cores)
  sdat <- fit$prepared
  trn <- as.integer(sdat$trainingLogical) == 1L
  id <- as.integer(sdat$id)
  ho_persons <- setdiff(unique(id[!trn]), unique(id[trn]))
  if(!length(ho_persons)) return(NULL)
  bigIRT_modify_marginal(fit, which(id %in% ho_persons), cores = cores, nodes = nodes)
}

## The training persons' marginal log-likelihood -- the fit's own logLik(),
## which over the training persons is the quadrature marginal heldoutPersonLogLik()
## computes for the held-out ones (test-modify-trainloglik.R) -- and the fit's
## number of free parameters: what an in-sample criterion (likelihood ratio,
## AIC, BIC) would judge a batch by. improveModel records both for every
## batch, so that the held-out gate can be set against those criteria on the
## same batches.
bigIRT_modify_train_loglik <- function(fit){
  sdat <- fit$prepared
  trn <- which(as.integer(sdat$trainingLogical) == 1L)
  ll <- logLik(fit, effective = FALSE)
  ## The nominal count includes item-specific coefficients whose covariate is
  ## zero on every one of the item's training responses: they have no data
  ## and stay at their prior's centre. A DIF batch's column is zero for every
  ## item outside the batch, so nominally two items with DIF count as a
  ## coefficient for every item in the bank. A criterion should not count
  ## those.
  nominal <- attr(ll, "nominal_df")
  inert <- 0
  if(isTRUE(as.integer(sdat$itemSpecificBetas) == 1L) && isTRUE(as.integer(sdat$NitemPreds) > 0L)){
    it <- as.integer(sdat$item)[trn]
    X <- as.matrix(sdat$itemPreds)[trn, , drop = FALSE]
    nz <- matrix(FALSE, as.integer(sdat$Nitems), ncol(X))
    s <- rowsum((X != 0) * 1, it, reorder = TRUE)
    nz[as.integer(rownames(s)), ] <- s > 0
    for(cols in list(sdat$AitemPreds, sdat$BitemPreds, sdat$CitemPreds, sdat$DitemPreds))
      if(length(cols)) inert <- inert + sum(!nz[, as.integer(cols), drop = FALSE])
  }
  list(loglik = as.numeric(ll), persons = length(unique(as.integer(sdat$id)[trn])), df = nominal - inert,
    nominal_df = nominal)
}

## A fit's marginal log-likelihood per person over the given rows of its
## prepared data (whole persons), integrating each person's ability by the
## fit's quadrature rule around their posterior mode from those rows.
bigIRT_modify_marginal <- function(fit, rows, cores = 1L, nodes = NULL){
  ho <- rows
  st <- bigIRT_score_setup(fit, cores = cores, rows = ho)
  rule <- bigIRT_score_rule(fit, st$K, nodes)
  aq <- bigIRT_score_agq(st, rule)
  ids <- sort(unique(st$rc$ids))
  K <- st$K; P0a <- st$prior_prec
  P0_at <- function(i) if(length(dim(P0a)) == 3L) matrix(P0a[, , i], K, K) else matrix(P0a, K, K)
  fm <- matrix(st$args$free_mask, ncol = K)
  ## The kernel's value omits the prior's normalising constant (constant
  ## within a model, not between models): 1/2 log|P0| - d/2 log(2 pi) over
  ## the person's free dimensions (the conditional precision of those, for a
  ## person with some abilities fixed).
  const <- vapply(ids, function(i){
    f <- which(fm[i, ] == 1L)
    if(!length(f)) return(0)
    Pf <- P0_at(i)[f, f, drop = FALSE]
    0.5 * as.numeric(determinant(Pf, logarithm = TRUE)$modulus) - 0.5 * length(f) * log(2 * pi)
  }, 0)
  bp <- aq$value_by_subj[ids] + const
  names(bp) <- (rownames(fit$pars$Ability) %||% as.character(seq_len(st$N)))[ids]
  list(loglik = sum(bp), persons = length(ids), responses = length(ho), by_person = bp)
}

## Held-out gain of model b over model a, paired by person: total gain and
## its z (mean gain over its standard error across persons).
## Between two alternatives that both passed the gate (each a list with the
## batch's `tr` -- its held-out evaluation `h` and `gain` -- and its number
## of `terms`): the one with fewer terms, unless the larger beats it on the
## held-out persons by the gate itself (gain >= minGain, paired z >= minZ).
## With equal terms, the larger gain. Choosing by the larger gain alone leaves
## near ties to noise: with a gap specific to one subdomain at 20,000
## simulated persons, DIF on all 20 of its items beats the 2-term effect by
## dimension in 9 of 50 runs, by 0.02 to 2.7 nats out of about 100. Returns
## whether `cand` replaces `best`, and the larger's gain and z over the
## smaller.
bigIRT_modify_prefer <- function(best, cand, minGain, minZ, clusters = NULL){
  if(isTRUE(all.equal(cand$terms, best$terms)))
    return(list(cand = isTRUE(cand$tr$gain > best$tr$gain), gain = NA_real_, z = NA_real_))
  cand_small <- cand$terms < best$terms
  small <- if(cand_small) cand else best
  large <- if(cand_small) best else cand
  gm <- bigIRT_modify_gain(small$tr$h, large$tr$h, clusters = clusters)
  large_wins <- isTRUE(gm$gain >= minGain && gm$z >= minZ)
  list(cand = if(cand_small) !large_wins else large_wins, gain = gm$gain, z = gm$z)
}

#' fitIRT() arguments for a model-building specification
#'
#' The model [improveModel()] chose (its `spec`), or a changed copy, as the
#' arguments of a [fitIRT()] call: its DIF, impact and ability terms built
#' into columns of the data, freed asymptotes, group dimensions and the
#' ability regression's coefficient sharing. Fit it with
#' `do.call(fitIRT, fitArgsFromSpec(data, spec, base))`, changing any
#' argument first (`startFrom`, `cores`, ...).
#'
#' A specification does not say on its own whether a covariate's effect is
#' shared across dimensions; `base$commonEffects` does. Take `base` from the
#' same run (`improveModel()$base`, saved in a build's checkpoint): a `base`
#' put together by hand without it refits the same specification with every
#' effect free on every dimension, a different model, without complaint.
#'
#' @param data The data given to [improveModel()].
#' @param spec A specification: `improveModel()$spec`, or a changed copy.
#' @param base The run's settings, `improveModel()$base`; or the
#'   `improveModel()` result, or anything else holding them as `$base`.
#' @return A list of arguments for [fitIRT()], `dat` among them.
#' @seealso [heldoutGain()] to compare two such fits on held-out persons.
#' @examples
#' \donttest{
#' set.seed(1)
#' sim <- simIRT(Nsubs = 300, Nitems = 15, NitemsAnswered = 15, ASD = .2, BSD = 1,
#'   logitCMean = -20, logitCSD = 0)
#' d <- as.data.frame(sim$dat)
#' d$group <- d$id %% 2
#' ## Item 3 is one logit harder for group 1.
#' hard <- d$Item == 3 & d$group == 1
#' d$score[hard] <- rbinom(sum(hard), 1, plogis(qlogis(d$p[hard]) - 1))
#' r <- improveModel(d, pl = 2, personCovariates = "group", maxRounds = 1, cores = 1)
#' args <- fitArgsFromSpec(d, r$spec, r$base)
#' names(args)
#' args$verbose <- 0  # change any argument before fitting
#' refit <- do.call(fitIRT, args)
#' }
#' @export
fitArgsFromSpec <- function(data, spec, base){
  if(is.list(base$base)) base <- base$base
  if(is.null(base$id) || is.null(base$item) || is.null(base$pl))
    stop("`base` must be improveModel()$base, or a result holding it.", call. = FALSE)
  bigIRT_modify_build(data, spec, base)
}

#' Held-out gain of one model over another
#'
#' The difference between two fits' held-out marginal log-likelihoods
#' ([heldoutPersonLogLik()]), over the persons both held out, with its z statistic:
#' the gate [improveModel()] applies to every change.
#'
#' @param a,b Results of [heldoutPersonLogLik()] for the two fits; the gain is
#'   `b` over `a`.
#' @param clusters Optional cluster label per person, named by person id, for
#'   a cluster-robust (CR1) standard error, as `improveModel(gateCluster = )`.
#' @return A list: `gain` (nats, summed over persons) and `z`.
#' @family held-out evaluation
#' @examples
#' set.seed(1)
#' sim <- simIRT(Nsubs = 300, Nitems = 15, NitemsAnswered = 15, ASD = .2, BSD = 1,
#'   logitCMean = -20, logitCSD = 0)
#' train <- which(sim$dat$id > 60)
#' f1 <- fitIRT(sim$dat, pl = 1, trainingRows = train, cores = 1, verbose = 0)
#' f2 <- fitIRT(sim$dat, pl = 2, trainingRows = train, cores = 1, verbose = 0)
#' ## Does the 2PL predict the held-out persons better than the 1PL?
#' heldoutGain(heldoutPersonLogLik(f1), heldoutPersonLogLik(f2))
#' @export
heldoutGain <- function(a, b, clusters = NULL){
  if(is.null(a$by_person) || is.null(b$by_person))
    stop("`a` and `b` must be results of heldoutPersonLogLik().", call. = FALSE)
  bigIRT_modify_gain(a, b, clusters = clusters)
}

## With `clusters` (cluster labels named by person), the standard error is
## cluster-robust (CR1): the summed gain's variance from the cluster totals of
## the centred per-person gains, times G/(G - 1). With every person in a
## cluster of their own it is exactly the default.
bigIRT_modify_gain <- function(a, b, clusters = NULL){
  p <- intersect(names(a$by_person), names(b$by_person))
  dlt <- b$by_person[p] - a$by_person[p]
  se <- if(is.null(clusters)) stats::sd(dlt) * sqrt(length(dlt)) else {
    cl <- clusters[p]
    if(anyNA(cl)) stop("gateCluster has no cluster for some held-out persons.")
    u <- rowsum(dlt - mean(dlt), cl)[, 1]; G <- length(u)
    if(G > 1L) sqrt(G / (G - 1) * sum(u^2)) else NA_real_
  }
  list(gain = sum(dlt), z = if(is.finite(se) && se > 0) sum(dlt) / se else NA_real_)
}

## Per-item tests of a fixed asymptote, against freeing it. At a fixed lower
## asymptote c (upper d), P = c + (d - c) logistic(eta) is linear in c (d),
## so the derivative of a response's leave-one-out probability pi is exact
## from pi itself: (d - pi)/(d - c) in c, (pi - c)/(d - c) in d. The
## response's score is that of the Bernoulli given the person's other
## responses, and its expected information follows (R/scores.R); the item's
## own free parameters are projected out. One-sided: an asymptote can only
## move inward, c up and d down. Returns item, side, n, z, p, one-step
## estimate (on the probability scale), and `identified`: the share of the
## asymptote's information left once the item's own parameters are projected
## out. Where an item is only ever answered near its difficulty (adaptive
## designs do this) the asymptote is nearly collinear with the slope and
## intercept, the share is small, and both the test and the one-step
## estimate rest on what little is left.
bigIRT_modify_asymptotes <- function(fit, sc, sides = c("lower", "upper"), minN = 50L,
                                     repeat_cov = TRUE){
  sdat <- fit$prepared
  R <- sc$rows; slots <- names(sc$slots)
  ## A fit with every item fixed has no item slots; as.matrix() of an empty
  ## data.table would drop the rows too.
  S <- if(length(slots)) as.matrix(R[, slots, with = FALSE]) else matrix(0, nrow(R), 0L)
  cfix <- as.integer(sdat$fixedClogit) == 1L; dfix <- as.integer(sdat$fixedDlogit) == 1L
  cval <- as.numeric(sdat$Cdata); dval <- as.numeric(sdat$Ddata)
  ## The fit's asymptotes, for an item whose other asymptote is free.
  ip <- data.table::as.data.table(fit$itemPars)
  m <- match(sc$item_labels, as.character(ip[[1L]]))
  cfit <- if("C" %in% names(ip)) ip$C[m] else rep(0, length(m))
  dfit <- if("D" %in% names(ip)) ip$D[m] else rep(1, length(m))
  by_item <- split(seq_len(nrow(R)), R$item)
  out <- list()
  for(side in sides){
    for(js in names(by_item)){
      j <- as.integer(js); u <- by_item[[js]]
      if(length(u) < minN) next
      if(side == "lower" && !cfix[j]) next
      if(side == "upper" && !dfix[j]) next
      c0 <- if(cfix[j]) cval[j] else cfit[j]
      d0 <- if(dfix[j]) dval[j] else dfit[j]
      if(!is.finite(c0)) c0 <- 0
      if(!is.finite(d0)) d0 <- 1
      pp <- R$ppred[u]; y <- R$y[u]
      dpi <- if(side == "lower") (d0 - pp) / (d0 - c0) else -(pp - c0) / (d0 - c0)
      s_new <- (y - pp) / (pp * (1 - pp)) * dpi
      nuis <- if(ncol(S)) which(sc$item_free[j, ]) else integer(0)
      Sa <- cbind(S[u, nuis, drop = FALSE], s_new)
      info <- bigIRT_score_expected_info(Sa, y, pp)
      tst <- ncol(Sa)
      pc <- bigIRT_score_lm_pieces(matrix(1, length(u), 1), matrix(1, length(u), 1), Sa, info,
        tst, seq_len(tst - 1L), persons = R$person[u], repeat_cov = repeat_cov)
      V <- as.numeric(pc$V)
      ## `info` is per response; the asymptote's own information is its sum.
      Itt <- as.numeric(bigIRT_score_kron(matrix(1, length(u), 1), matrix(1, length(u), 1), info, tst, tst))
      z <- if(V > 0) pc$Ustar / sqrt(V) else NA_real_
      out[[length(out) + 1L]] <- data.table::data.table(item = sc$item_labels[j], side = side,
        n = length(u), z = z, p = stats::pnorm(z, lower.tail = FALSE),
        estimate = if(V > 0) pc$Ustar / V else NA_real_, identified = V / Itt)
    }
  }
  data.table::rbindlist(out)
}

## Per-item tests of the response function's SHAPE: curvature in ability that
## the item's own parameters (intercept, slope, asymptotes) cannot express.
## Two terms are added to the item's linear predictor,
## gamma2 He2(t) + gamma3 He3(t), with t the person's ability along the
## item's loadings and He2 = t^2 - 1, He3 = t^3 - 3t (Hermite polynomials,
## orthogonal to 1 and t under a standard normal ability). Their scores are
## exact posterior expectations from one quadrature pass (the kernel's
## `shape_out`); the item's free parameters are projected out (C(alpha)) and
## the expected information is that of the leave-one-out Bernoulli, as for
## every item test here. Two-sided, 2 df. A significant item is one whose
## curve bends where the model's cannot: a plateau, a dip, a curve steeper on
## one side than the other. Returns item, n, LM, df, p, the one-step gammas,
## and dP: the largest change they make in the probability of a correct
## response over t in [-2.5, 2.5] along the item's fitted curve.
bigIRT_modify_shape <- function(fit, cores = 1L, nodes = NULL, minN = 50L, repeat_cov = TRUE){
  st <- bigIRT_score_setup(fit, cores = cores)
  sdat <- st$sdat; K <- st$K
  slots <- bigIRT_score_free_slots(sdat)
  rule <- bigIRT_score_rule(fit, K, nodes)
  aq <- bigIRT_score_agq(st, rule, row_out = 1L, slot_out = as.integer(slots),
    row_hold = if(any(st$hold == 1L)) st$hold else integer(0), shape_out = 1L)
  rc <- st$rc
  ns <- length(slots)
  sm <- aq$row_scores; sh <- aq$shape
  g0 <- sm[, ns + 1L]; pp <- sm[, ns + 2L]
  y <- as.integer(sdat$score[rc$rows])
  he2 <- sh[, 2] - g0
  he3 <- sh[, 3] - 3 * sh[, 1]
  S <- sm[, seq_len(ns), drop = FALSE]
  free <- bigIRT_score_item_free(sdat, slots)
  item_labels <- rownames(fit$pars$B) %||% as.character(seq_len(sdat$Nitems))
  ## The item's fitted curve along t, for the effect size.
  re <- bigIRT_laplace_row_effective(st$state, sdat, thetaBase = matrix(0, st$N, K), rows = rc$rows[!duplicated(rc$items)])
  first <- rc$items[!duplicated(rc$items)]
  anorm <- sqrt(rowSums(re$loadings^2))
  tg <- seq(-2.5, 2.5, by = .05)
  keep_row <- if(any(st$hold == 1L)) st$hold == 0L else rep(TRUE, length(y))
  by_item <- split(which(keep_row), rc$items[keep_row])
  out <- vector("list", length(by_item))
  for(ix in seq_along(by_item)){
    j <- as.integer(names(by_item)[ix]); u <- by_item[[ix]]
    if(length(u) < minN) next
    nuis <- which(free[j, ])
    Sa <- cbind(S[u, nuis, drop = FALSE], he2[u], he3[u])
    info <- bigIRT_score_expected_info(Sa, y[u], pp[u])
    m <- ncol(Sa)
    pc <- tryCatch(bigIRT_score_lm_pieces(matrix(1, length(u), 1), matrix(1, length(u), 1), Sa, info,
      c(m - 1L, m), seq_len(m - 2L), persons = rc$ids[u], repeat_cov = repeat_cov),
      error = function(e) NULL)
    if(is.null(pc)) next
    V <- as.matrix(pc$V); U <- pc$Ustar
    pv <- bigIRT_score_pinv(V)
    LM <- as.numeric(crossprod(U, pv$inv %*% U))
    gam <- as.numeric(pv$inv %*% U)
    f <- match(j, first)
    eta0 <- anorm[f] * tg - re$b_row[f]
    cc <- re$c_row[f]; dd <- re$d_row[f]
    P0 <- bigIRT_icc(eta0, cc, dd)
    P1 <- bigIRT_icc(eta0 + gam[1] * (tg^2 - 1) + gam[2] * (tg^3 - 3 * tg), cc, dd)
    out[[ix]] <- data.table::data.table(item = item_labels[j], n = length(u), LM = LM, df = pv$rank,
      p = stats::pchisq(LM, pv$rank, lower.tail = FALSE), gamma2 = gam[1], gamma3 = gam[2],
      dP = max(abs(P1 - P0)))
  }
  data.table::rbindlist(out)
}

## The data and fitIRT() arguments for a model specification: the base
## arguments plus the terms added so far. Ability terms are indicators (a
## factor, or few values) or a centred 3-df natural spline of a person
## covariate. DIF terms are the covariate's basis times an indicator of the
## selected items, with item-specific coefficients, so only those items get
## one (any other item's column is zero and its coefficient stays at zero).
## Freed asymptotes go through itemDat with pl raised to 3 or 4; group
## dimensions through `loadings`, each set's items loading on their own
## scale and on the set's dimension, uncorrelated with the others.
##
## Also: `spec$impact`, covariates whose effect on ability is added (the
## response-level basis, only the columns the ability predictors do not
## already span: a DIF covariate's impact must be in the model before its DIF
## is judged); `spec$pooled`, the sides ("lower", "upper") whose asymptote is
## freed on every item, pooled by the asymptote priors; `spec$partition`, an
## item-set column that covers every item, whose levels become correlated
## ability dimensions.
bigIRT_modify_build <- function(dat, spec, base){
  ## A new table on the same column vectors, not a copy of them: the build
  ## only adds whole columns (set() with a full-length value replaces a
  ## column, it never writes into one), and a full copy for every batch and
  ## screen would hold a second copy of the data beside each fit (on
  ## Mindsteps about 6 GB).
  d <- data.table::setDT(as.list(dat))
  it <- as.character(d[[base$item]])
  pp <- spec$personPreds
  for(a in spec$abil){
    B <- bigIRT_modify_basis(d[[a$covariate]], a$kind)
    nm <- paste0(".abil_", make.names(a$covariate), "_", seq_len(ncol(B)))
    for(k in seq_len(ncol(B))) data.table::set(d, j = nm[k], value = B[, k])
    pp <- c(pp, nm)
  }
  for(v in spec$impact){
    z <- d[[v]]
    B <- bigIRT_modify_basis(z, if(bigIRT_is_categorical(z)) "factor" else "linear")
    keep <- bigIRT_modify_unspanned(d, pp, B)
    nm <- paste0(".imp_", make.names(v), "_", seq_len(ncol(B)))
    for(k in keep) data.table::set(d, j = nm[k], value = B[, k])
    pp <- c(pp, nm[keep])
  }
  Bp <- character(); Ap <- character()
  for(t in bigIRT_modify_merge_dif(spec$dif)){
    B <- bigIRT_modify_basis(d[[t$covariate]], t$kind)
    mask <- it %in% t$items
    nm <- paste0(".dif_", t$parameter, "_", make.names(t$covariate), "_", seq_len(ncol(B)))
    for(k in seq_len(ncol(B))) data.table::set(d, j = nm[k], value = B[, k] * mask)
    if(t$parameter == "B") Bp <- c(Bp, nm) else Ap <- c(Ap, nm)
  }
  stopifnot(!anyDuplicated(Bp), !anyDuplicated(Ap))
  pl <- base$pl
  free_c <- "lower" %in% spec$pooled; free_d <- "upper" %in% spec$pooled
  if(length(spec$upper) || free_d) pl <- 4L else if(length(spec$lower) || free_c) pl <- max(pl, 3L)
  items <- unique(it)
  itemDat <- NA
  if(pl > base$pl){
    itemDat <- data.frame(items, B = NA_real_,
      C = if(base$pl >= 3L || free_c) NA_real_ else ifelse(items %in% spec$lower, NA_real_, 0),
      D = if(base$pl >= 4L || free_d) NA_real_ else ifelse(items %in% spec$upper, NA_real_, 1))
    names(itemDat)[1] <- base$item
    if(pl < 4L) itemDat$D <- NULL
    ## Every asymptote free on both sides: nothing left to fix.
    if(all(is.na(itemDat$C)) && (is.null(itemDat$D) || all(is.na(itemDat$D)))) itemDat <- NA
  }
  scale <- if(length(spec$partition)) spec$partition else base$scale
  loadings <- NA
  fa <- base$fitArgs
  if(length(spec$partition)) fa$estimateAbilityCorr <- TRUE
  if(length(spec$groups)){
    sc0 <- as.character(d[[base$scale]])
    own <- tapply(sc0, it, function(x) x[1])
    sc1 <- sc0
    for(k in seq_along(spec$groups)) sc1[it %in% spec$groups[[k]]$items] <- paste0(".g", k)
    data.table::set(d, j = ".bigIRT_scale", value = sc1)
    scale <- ".bigIRT_scale"
    cols <- c(sort(unique(sc0)), paste0(".g", seq_along(spec$groups)))
    L <- matrix(0, length(items), length(cols), dimnames = list(items, cols))
    L[cbind(items, own[items])] <- NA
    for(k in seq_along(spec$groups)) L[items %in% spec$groups[[k]]$items, paste0(".g", k)] <- NA
    loadings <- L
  }
  ## The ability predictors' effects across dimensions (base$commonEffects):
  ## one effect common to a partition's dimensions, none on a group
  ## dimension, so that a dimension is judged on the dependence it explains
  ## and not on group differences. The covariates in spec$bydim have their
  ## own effect on each dimension.
  map <- NULL
  if(isTRUE(base$commonEffects) && length(pp) && (length(spec$partition) || length(spec$groups))){
    own <- bigIRT_modify_bydim_terms(spec, pp, base)
    if(length(spec$partition)){
      rows <- unique(as.character(d[[spec$partition]])); gen <- rep(FALSE, length(rows))
    } else {
      rows <- colnames(loadings); gen <- rows %in% as.character(unique(d[[base$scale]]))
    }
    map <- matrix(0L, length(rows), length(pp), dimnames = list(rows, pp)); n <- 0L
    for(p in pp){
      if(length(spec$partition) && !p %in% own){ n <- n + 1L; map[, p] <- n; next }
      ## Each general dimension's own, as without groups; a group dimension's
      ## only for the covariates freed by dimension.
      fr <- gen | p %in% own
      map[fr, p] <- n + seq_len(sum(fr)); n <- n + sum(fr)
    }
  }
  args <- c(list(dat = d, score = base$score, id = base$id, item = base$item, scale = scale, pl = pl,
    personPreds = pp, BitemPreds = Bp, AitemPreds = Ap, itemSpecificBetas = length(c(Bp, Ap)) > 0,
    itemDat = itemDat, loadings = loadings, normalise = FALSE, abilityBetaMap = map), fa)
  args
}

## Tests of each covariate's effect on ability differing by dimension, at a
## fit whose ability regression shares it across dimensions (abilityBetaMap).
## `terms` names, for each covariate, the ability predictors that carry its
## effect; their person means are tested on every dimension, against the
## nuisance the fit has (an intercept per dimension, and every predictor's
## coefficients as shared or zeroed), so what is tested is what freeing
## them by dimension would add: K - 1 directions per term on a partition,
## one per group dimension. With many responses a person, a gap specific to
## one dimension is taken up by that dimension's abilities and barely shows
## item by item as DIF; it shows here, as a misfit of the ability
## regression. So it is a screen of its own, not one offered after DIF flags:
## since such a gap barely shows as DIF, it would not be reached. A
## row-varying predictor enters by its person mean, an approximation for a
## screen.
bigIRT_modify_bydim_tests <- function(sc, terms){
  K <- sc$K; P <- sc$persons
  if(K < 2L || !length(terms) || is.null(sc$person_pred_means) || is.null(sc$ability_beta_map)) return(NULL)
  dn <- as.character(seq_len(K))
  S <- as.matrix(P[, paste0("mu", dn), with = FALSE])
  ic <- character()
  for(l in seq_len(K)) for(k in seq_len(l)) ic <- c(ic, paste0("Imu.", k, ".", l))
  info <- as.matrix(P[, ic, with = FALSE])
  X <- as.matrix(sc$person_pred_means)
  Nb <- cbind(1, X)
  ntrans <- bigIRT_score_nuis_map(sc$ability_beta_map, K, ncol(X))
  if(is.null(ntrans)) return(NULL)
  data.table::rbindlist(lapply(names(terms), function(v){
    j <- match(terms[[v]], sc$person_preds)
    if(!length(j) || anyNA(j)) return(NULL)
    pc <- bigIRT_score_lm_pieces(X[, j, drop = FALSE], Nb, S, info, seq_len(K), seq_len(K), ntrans = ntrans)
    pv <- bigIRT_score_pinv(pc$V)
    if(pv$rank == 0L) return(NULL)
    lm <- as.numeric(crossprod(pc$Ustar, pv$inv %*% pc$Ustar))
    data.table::data.table(covariate = v, terms = length(j), LM = lm, df = pv$rank,
      p = stats::pchisq(lm, pv$rank, lower.tail = FALSE))
  }))
}

## The ability predictors that carry a covariate's effect, among `pp`: the
## predictor of that name, those `abilityTerms` names for it, and the terms
## improveModel() added for it (its ability terms and its impact).
bigIRT_modify_cov_terms <- function(v, pp, abilityTerms = list()){
  mn <- gsub(".", "\\.", make.names(v), fixed = TRUE)
  pp[pp %in% c(v, abilityTerms[[v]]) | grepl(paste0("^\\.(abil|imp)_", mn, "_[0-9]+$"), pp)]
}

bigIRT_modify_bydim_terms <- function(spec, pp, base)
  unique(unlist(lapply(spec$bydim, bigIRT_modify_cov_terms, pp = pp, abilityTerms = base$abilityTerms)))

## DIF along one covariate and parameter is one term -- one set of columns,
## with a coefficient per item -- so a later batch along a covariate already
## in the model adds its items to that term. As separate entries they would
## share a column name, and the later would overwrite the earlier's column
## with its own items' mask, dropping the earlier items' DIF.
bigIRT_modify_merge_dif <- function(dif){
  if(length(dif) < 2L) return(dif)
  key <- vapply(dif, function(t) paste(t$covariate, t$parameter, sep = "\r"), "")
  unname(lapply(split(seq_along(dif), factor(key, levels = unique(key))), function(ix){
    t <- dif[[ix[1L]]]
    t$items <- unique(unlist(lapply(dif[ix], `[[`, "items")))
    t
  }))
}

## Which columns of B add to the span of the ability predictors `pp` (with an
## intercept), judged on up to 200,000 evenly spaced rows. A covariate whose
## effect is already in the model in another form (context indicators split
## into a person mean and a deviation, say) adds nothing; its other levels do.
bigIRT_modify_unspanned <- function(d, pp, B, max_rows = 2e5L, tol = 1e-7){
  n <- nrow(d)
  idx <- if(n > max_rows) unique(round(seq(1, n, length.out = max_rows))) else seq_len(n)
  X <- matrix(1, length(idx), 1L)
  if(length(pp)) X <- cbind(X, as.matrix(d[idx, pp, with = FALSE]))
  r0 <- qr(X, tol = tol)$rank
  keep <- integer(0)
  for(k in seq_len(ncol(B))){
    X1 <- cbind(X, B[idx, k])
    r1 <- qr(X1, tol = tol)$rank
    if(r1 > r0){ X <- X1; r0 <- r1; keep <- c(keep, k) }
  }
  keep
}

## A covariate's basis over the response rows (R/basis.R): indicators for a
## factor or few values (0 columns with a single level), else a natural
## spline (3 df) for ability terms or the value for DIF terms (kind
## "linear"), centred over the rows. A person-level covariate's rows all
## carry its value, so its basis is that, weighted by responses.
bigIRT_modify_basis <- function(z, kind){
  if(kind == "factor")
    return(unname(bigIRT_covariate_basis(z, "factor")) %||% matrix(0, length(z), 0L))
  if(kind == "linear"){
    z <- as.numeric(z)
    return(matrix(z - mean(z, na.rm = TRUE), ncol = 1L))
  }
  B <- unname(bigIRT_covariate_basis(z, "spline", df = 3L)); attr(B, "at") <- NULL
  sweep(B, 2, colMeans(B))
}

## Tests of a group dimension per candidate item set (shared person effect
## u ~ N(0, tau^2) on the set's linear predictors), against tau^2 = 0. The
## per-person scores are independent across persons, so their sum is tested
## against their outer product, with the set's own item parameters projected
## out (by their per-person scores, sandwich::estfun()) when that is
## affordable, and conservatively not otherwise. One-sided: a variance is not
## negative. Returns set, items, persons, z, p, one-step tau^2.
##
## The one-step tau^2 divides the score by its NULL information, the summed
## squares of the persons' scores in data simulated from the fitted model
## (`nsimNull` data sets), not by the observed outer product. Under the
## alternative every person's score has a mean of order k^2 tau^2 (k their
## responses in the set), and the observed outer product carries those
## squared means: with true SD 0.5 the observed-outer-product estimate falls
## from 0.52 to 0.09 as k goes from 5 to 100 items per person, while the null
## information holds it steady (diag_set_onestep*.R in the model-building
## study). On Mindsteps it puts subdomains at SD 0.06 that a correlated
## three-subdomain model shows to be distinct. The test itself (z) uses the
## observed outer product, which is right under the null.
bigIRT_modify_groups <- function(fit, sc, sets, cores = 1L, nodes = NULL, max_proj = 200L,
  nsimNull = 2L, seed = 1L, persons = NULL){
  ## `persons` (logical, one per person): sum over these persons only -- the
  ## half not used to choose a set from the scores (modificationTests()).
  if(!length(sets)) return(NULL)
  ## The kernel takes one set per response, so overlapping sets (a subdomain
  ## and a competence area within it) cannot share a pass: labelling them in
  ## one pass would let the last set take every shared item. Sets are dealt
  ## into layers of disjoint sets, one pass per layer.
  ni <- length(sc$item_labels)
  layer_of <- integer(length(sets)); used <- list()
  for(k in seq_along(sets)){
    idx <- match(sets[[k]], sc$item_labels)
    L <- 1L
    while(L <= length(used) && any(used[[L]][idx])) L <- L + 1L
    if(L > length(used)) used[[L]] <- logical(ni)
    used[[L]][idx] <- TRUE; layer_of[k] <- L
  }
  st <- bigIRT_score_setup(fit, cores = cores)
  rule <- bigIRT_score_rule(fit, st$K, nodes)
  soi_of <- lapply(seq_along(used), function(L){
    ks <- which(layer_of == L); soi <- integer(ni)
    for(j in seq_along(ks)) soi[match(sets[[ks[j]]], sc$item_labels)] <- j
    list(ks = ks, soi = soi)
  })
  scores <- function(s){
    Tm <- matrix(0, st$N, length(sets))
    for(l in soi_of) Tm[, l$ks] <- bigIRT_modify_vc_scores(fit, l$soi, st = s, rule = rule)
    Tm
  }
  pk <- if(is.null(persons)) rep(TRUE, st$N) else as.logical(persons)
  Tm <- scores(st)[pk, , drop = FALSE]
  V0 <- rep(NA_real_, length(sets))
  if(nsimNull > 0L){
    bigIRT_local_seed(seed)
    ## (A matrix even for one set, which vapply would return as a vector.)
    V0 <- rowMeans(matrix(vapply(seq_len(nsimNull), function(b)
      colSums(scores(bigIRT_modify_null_state(st))[pk, , drop = FALSE]^2),
      numeric(length(sets))), nrow = length(sets)))
  }
  out <- list()
  for(k in seq_along(sets)){
    t <- Tm[, k]
    its <- sets[[k]]
    persons <- sum(t != 0)
    if(persons < 10L || length(its) < 2L) next
    U <- sum(t); V <- V_raw <- sum(t^2)
    Psi <- tryCatch(if(sum(sc$item_free[match(its, sc$item_labels), ]) <= max_proj)
      estfun.bigIRT_scores(sc, items = its)[pk, , drop = FALSE] else NULL, error = function(e) NULL)
    if(!is.null(Psi) && ncol(Psi)){
      tp <- crossprod(Psi, t); pinv <- bigIRT_score_pinv(crossprod(Psi))$inv
      U <- U - as.numeric(crossprod(tp, pinv %*% colSums(Psi)))
      V <- V - as.numeric(crossprod(tp, pinv %*% tp))
    }
    z <- if(V > 0) U / sqrt(V) else NA_real_
    ## The null information, reduced by the projection in the same proportion
    ## as the observed outer product.
    I0 <- if(is.finite(V0[k]) && V0[k] > 0 && V_raw > 0) V0[k] * V / V_raw else V
    out[[length(out) + 1L]] <- data.table::data.table(set = names(sets)[k], items = length(its),
      persons = persons, z = z, p = stats::pnorm(z, lower.tail = FALSE),
      tau2 = if(I0 > 0) max(U / I0, 0) else NA_real_)
  }
  data.table::rbindlist(out)
}

## Exploratory dimensions from the scores alone. M = sum over persons of
## E[g g' + diag(h)], items by items, is the score for adding residual
## covariance among items; a new dimension with loadings v has score v'Mv/2,
## so the direction most worth adding is M's leading eigenvector, and no
## item covariate is needed to find it. M is never formed: M v is one
## quadrature pass (src/agq_backend.cpp), so a few dozen passes give the
## leading eigenpairs even for thousands of items. Entries are scaled by the
## items' response counts, D^-1/2 M D^-1/2, so that heavily answered items do
## not dominate the direction.
bigIRT_modify_mv <- function(st, rule, V, scl, rowmask = NULL){
  Vr <- (V * scl)[st$rc$items, , drop = FALSE]
  ## A row with weight zero contributes nothing, and neither does any row of
  ## a person whose rows all have weight zero: M from those persons only.
  if(!is.null(rowmask)) Vr <- Vr * rowmask
  aq <- bigIRT_score_agq(st, rule, mv_v = Vr)
  out <- matrix(0, nrow(V), ncol(V))
  sm <- rowsum(aq$mv, st$rc$items, reorder = TRUE)
  out[as.integer(rownames(sm)), ] <- sm
  out * scl
}

## Leading (largest algebraic) eigenpairs of the scaled M by subspace
## iteration with Rayleigh-Ritz, shifted when the largest-magnitude
## eigenvalue is negative.
bigIRT_modify_eigen <- function(st, rule, m = 2L, iters = 60L, tol = 1e-6, seed = 1L, rowmask = NULL){
  J <- max(st$rc$items)
  scl <- 1 / sqrt(pmax(tabulate(st$rc$items[if(is.null(rowmask)) TRUE else rowmask > 0], J), 1))
  bigIRT_local_seed(seed)
  V <- qr.Q(qr(matrix(stats::rnorm(J * m), J, m)))
  run <- function(shift){
    vals <- rep(NA_real_, m)
    for(it in seq_len(iters)){
      W <- bigIRT_modify_mv(st, rule, V, scl, rowmask) + shift * V
      H <- crossprod(V, W); e <- eigen((H + t(H)) / 2, symmetric = TRUE)
      Vn <- qr.Q(qr(W %*% e$vectors))
      new <- e$values - shift
      if(all(is.finite(vals)) && max(abs(new - vals)) < tol * max(1, abs(new))) { V <- V %*% e$vectors; vals <- new; break }
      vals <- new; V <- Vn
    }
    list(values = vals, vectors = V)
  }
  r <- run(0)
  if(r$values[1] < 0 || any(r$values < 0)){
    s <- 1.5 * max(abs(r$values))
    r <- run(s)
  }
  o <- order(r$values, decreasing = TRUE)
  list(values = r$values[o], vectors = r$vectors[, o, drop = FALSE])
}

## Responses simulated from the fitted model for the same persons and items:
## base abilities from each person's prior (ability regression and SD), each
## response from its item curve. For the reference distribution of the
## leading eigenvalue.
bigIRT_modify_simulate <- function(st){
  K <- st$K; N <- st$N
  P0a <- st$prior_prec
  P0 <- if(length(dim(P0a)) == 3L) matrix(P0a[, , 1], K, K) else matrix(P0a, K, K)
  Lc <- chol(solve(P0))
  th <- st$args$prior_mean + matrix(stats::rnorm(N * K), N, K) %*% Lc
  re <- bigIRT_laplace_row_effective(st$state, st$sdat, thetaBase = th, rows = st$rc$rows, context = st$rc)
  p <- bigIRT_icc(re$eta_row, re$c_row, re$d_row)
  as.integer(stats::runif(length(p)) < p)
}

## The scoring state for responses simulated from the fitted model: same
## persons, items and rule, new responses, each person's posterior re-solved.
bigIRT_modify_null_state <- function(st){
  s2 <- st
  s2$args$score <- bigIRT_modify_simulate(st)
  s2$args_post <- if(any(st$hold == 1L)) bigIRT_score_args_rows(s2$args, st$hold == 0L) else s2$args
  s2$posterior <- do.call(bigIRT_laplace_person_step_block_cpp_impl, c(s2$args_post, list(
    theta_init = st$posterior$theta_mode, jitter = 1e-6, max_attempts = 8L, max_iter = 100L,
    tol = 1e-10, keep_covariance = FALSE)))
  s2
}

bigIRT_modify_dimensions <- function(fit, m = 2L, nsim = 19L, iters = 60L, cores = 1L, nodes = NULL, seed = 1L,
  persons = NULL){
  ## `persons` (logical, one per person): find the directions from these
  ## persons only, so that sets chosen from them can be tested on the others.
  st <- bigIRT_score_setup(fit, cores = cores)
  rule <- bigIRT_score_rule(fit, st$K, nodes)
  rowmask <- if(is.null(persons)) NULL else as.numeric(as.logical(persons)[st$rc$ids])
  obs <- bigIRT_modify_eigen(st, rule, m = m, iters = iters, seed = seed, rowmask = rowmask)
  null <- numeric(0)
  if(nsim > 0L){
    bigIRT_local_seed(seed + 1L)
    null <- vapply(seq_len(nsim), function(b)
      bigIRT_modify_eigen(bigIRT_modify_null_state(st), rule, m = 1L, iters = iters, seed = seed + b,
        rowmask = rowmask)$values[1], 0)
  }
  item_labels <- rownames(fit$pars$B) %||% as.character(seq_len(fit$prepared$Nitems))
  list(values = obs$values, vectors = obs$vectors, null = null,
    p = vapply(obs$values, bigIRT_modify_null_p, 0, null = null), item_labels = item_labels)
}

## The p-value of an eigenvalue against the simulated null of the leading
## one: empirical, or from a normal fitted to the null draws when the value
## lies beyond all of them (where the empirical p is only a bound, 1/(B+1)).
bigIRT_modify_null_p <- function(x, null){
  if(!length(null)) return(NA_real_)
  if(x <= max(null) || length(null) < 5L) return((1 + sum(null >= x)) / (1 + length(null)))
  stats::pnorm((x - mean(null)) / stats::sd(null), lower.tail = FALSE)
}

#' Score tests for modifying a fitted model
#'
#' Tests candidate changes to a fit at the fit itself, without fitting any
#' alternative: covariates of ability, DIF on item intercepts or slopes along
#' person or response covariates, per-item lower and upper asymptotes, and
#' group dimensions shared by sets of items. Each comes with a one-step
#' estimate of the change.
#'
#' Ability covariates and DIF use [scoreTest()] (DIF purified, so it is
#' measured against anchors, with effect sizes). An asymptote fixed at c (or
#' d) is tested against freeing it: P is linear in c, so a response's score is
#' exact from its leave-one-out probability. A set of items is tested for a
#' shared person effect u ~ N(0, tau^2) on their linear predictors, the
#' variance-component score test (Lin, 1997) from each person's posterior
#' expectation of (sum g)^2 + sum h over the set; a significant one is local
#' dependence among the set's items, which a group dimension models.
#' Asymptote and group tests are one-sided.
#'
#' @param fit A fit from [fitIRT()].
#' @param dat The data the fit was made from (for covariates and item sets).
#' @param personCovariates Columns of `dat` constant within person: tested as
#'   covariates of ability, and for DIF.
#' @param responseCovariates Columns of `dat` varying by response: tested for
#'   DIF.
#' @param itemSets Columns of `dat` constant within item; each level with at
#'   least `minSetItems` items is a candidate group dimension.
#' @param dif Item parameters tested for DIF: `"B"` (intercept), `"A"`
#'   (slope), or none.
#' @param difCovariates The covariates tested for DIF, among
#'   `personCovariates` and `responseCovariates`; `NULL` (default) tests all
#'   of them. Each is a purified screen over every item, the costly part on
#'   large data.
#' @param asymptotes `"lower"`, `"upper"`, both or none.
#' @param purify Purify the DIF tests (recommended: it sets the anchors).
#' @param exploratory Look for group dimensions in the scores alone (the
#'   leading directions of residual covariance), as well as in `itemSets`.
#' @param nsimDim Data sets simulated from the fit for the null distribution
#'   of the leading eigenvalue.
#' @param minSetItems Smallest item set tested for a group dimension.
#' @param shape Also test each item's response function for curvature its
#'   own parameters cannot express (`shape`, below). Diagnostic only:
#'   [improveModel()] does not add such terms.
#' @param cores Threads.
#' @param byDimension A named list: for each covariate, the ability
#'   predictors that carry its effect, tested for an effect that differs by
#'   dimension. Only meaningful at a fit that shares those effects across its
#'   dimensions ([fitIRT()]'s `abilityBetaMap`); [improveModel()] supplies it.
#' @return A list of data.tables: `ability`, `dif` (with effect sizes),
#'   `asymptotes`, `groups`, `bydim` (effects by dimension); each with
#'   p-values adjusted by Benjamini-Hochberg (`p_fdr`) within its kind; and
#'   `dimensions`, the exploratory eigenpairs with their null draws.
#' @seealso [improveModel()], [scoreTest()]
#' @examples
#' \donttest{
#' set.seed(1)
#' sim <- simIRT(Nsubs = 300, Nitems = 15, NitemsAnswered = 15, ASD = .2, BSD = 1,
#'   logitCMean = -20, logitCSD = 0)
#' d <- as.data.frame(sim$dat)
#' d$group <- d$id %% 2
#' ## Item 3 is one logit harder for group 1.
#' hard <- d$Item == 3 & d$group == 1
#' d$score[hard] <- rbinom(sum(hard), 1, plogis(qlogis(d$p[hard]) - 1))
#' fit <- fitIRT(d, pl = 2, cores = 1, verbose = 0)
#' modificationTests(fit, d, personCovariates = "group")
#' }
#' @export
modificationTests <- function(fit, dat, personCovariates = character(), responseCovariates = character(),
  itemSets = character(), dif = c("B", "A"), difCovariates = NULL, asymptotes = c("lower", "upper"), purify = TRUE,
  exploratory = TRUE, nsimDim = 19L, minSetItems = 3L, shape = FALSE, cores = 1L, byDimension = list()){
  bigIRT_local_threads(cores)
  bigIRT_check_options()
  if(is.null(difCovariates)) difCovariates <- c(personCovariates, responseCovariates)
  if(length(bad <- setdiff(difCovariates, c(personCovariates, responseCovariates))))
    stop("difCovariates not among personCovariates or responseCovariates: ", paste(bad, collapse = ", "))
  dat <- data.table::as.data.table(dat)
  idc <- fit$call_args$id %||% "id"; itc <- fit$call_args$item %||% "Item"
  sc <- scoreContributions(fit, cores = cores)
  idn <- sc$id_name; itn <- sc$item_name
  if(!idn %in% names(dat)) idn <- idc
  if(!itn %in% names(dat)) itn <- itc
  pv <- function(v){
    x <- dat[, list(z = get(v)[1]), by = c(idn)]
    out <- data.frame(id = as.character(x[[idn]])); names(out) <- sc$id_name
    out[[v]] <- if(bigIRT_is_categorical(x$z)) factor(x$z) else x$z
    out
  }
  fdr <- function(x, col = "p") if(!is.null(x) && nrow(x)) x[, p_fdr := stats::p.adjust(get(col), "BH")] else x
  ## A screen that fails is left out, but said so: silently dropped, a failed
  ## DIF screen would look exactly like a covariate with no DIF candidates.
  ## The screens' own warnings are muffled, except the one saying that
  ## purification fell back on its anchor floor, which is passed on.
  failed <- character(); floored <- character()
  screen <- function(expr, what) withCallingHandlers(
    tryCatch(expr, error = function(e){ failed <<- c(failed, sprintf("%s: %s", what, conditionMessage(e))); NULL }),
    warning = function(w){
      if(inherits(w, "bigIRT_anchor_floor")) floored <<- c(floored, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  ## Covariates of ability not already in the model.
  ab <- data.table::rbindlist(lapply(personCovariates, function(v){
    cv <- pv(v); isf <- is.factor(cv[[v]])
    r <- screen(scoreTest(sc, cv, parameters = "Ability", form = if(isf) "factor" else "spline"),
      sprintf("ability, %s", v))
    if(is.null(r) || !nrow(r$tests)) return(NULL)
    data.table::data.table(covariate = v, kind = if(isf) "factor" else "spline", LM = r$tests$LM[1],
      df = r$tests$df[1], p = r$tests$p[1])
  }), fill = TRUE)
  ab <- fdr(ab)
  ## DIF, purified, with effect sizes.
  dl <- list()
  for(v in difCovariates) for(par in dif){
    ## A response covariate with few values is a factor, as a person
    ## covariate is (pv; bigIRT_is_categorical).
    cv <- if(v %in% personCovariates) pv(v) else {
      z <- dat[[v]]
      o <- data.frame(z = if(bigIRT_is_categorical(z)) factor(z) else z)
      names(o) <- v; o
    }
    r <- screen(scoreTest(fit, cv, parameters = par, purify = purify, effects = TRUE, cores = cores,
      contributions = sc), sprintf("DIF in %s along %s", par, v))
    if(is.null(r) || !nrow(r$tests)) next
    e <- r$effects
    eff <- if(is.null(e)) NULL else e[, list(dP = dP[which.max(abs(dP))], dP_abs = max(dP_abs)), by = item]
    t <- r$tests[, list(item, covariate = v, parameter = par, form, n, LM, p, p_fdr)]
    if(!is.null(eff)) t <- merge(t, eff, by = "item", all.x = TRUE)
    t[, kind := if(is.factor(cv[[v]])) "factor" else "linear"]
    dl[[length(dl) + 1L]] <- t
  }
  di <- data.table::rbindlist(dl, fill = TRUE)
  ## Effects by dimension, for covariates whose effect the fit shares across
  ## dimensions.
  bd <- if(length(byDimension)) fdr(screen(bigIRT_modify_bydim_tests(sc, byDimension), "effects by dimension")) else NULL
  for(m in floored) warning(warningCondition(m, class = "bigIRT_anchor_floor"))
  if(length(failed)) warning("These screens failed and are left out: ", paste(failed, collapse = "; "), call. = FALSE)
  ## Asymptotes and group dimensions.
  as <- if(length(asymptotes)) fdr(bigIRT_modify_asymptotes(fit, sc, sides = asymptotes)) else NULL
  gr <- NULL; dims <- NULL
  sets <- list()
  for(s in itemSets){
    x <- unique(dat[, c(itn, s), with = FALSE])
    for(l in sort(unique(as.character(x[[s]])))){
      its <- intersect(as.character(x[[itn]][as.character(x[[s]]) == l]), sc$item_labels)
      if(length(its) >= minSetItems && length(its) < length(sc$item_labels)) sets[[paste0(s, "=", l)]] <- its
    }
  }
  ## From the scores alone: the leading directions of residual covariance,
  ## against their simulated null, found from a random half of the persons;
  ## a direction's heavily loading items, split by sign, become candidate
  ## sets, tested and sized on the OTHER half. A set chosen by maximising over
  ## the same persons it is then tested on looks larger than it is: on
  ## Mindsteps such sets read SD 2.3 to 3.8 where the named sets read 0.35 to
  ## 0.60. On the other half the choice is fixed in advance, so the set's own
  ## test is valid and its size unbiased.
  ## The set a batch would add takes its members from the same direction
  ## found on all persons (matched to the half's, sign aligned): half the
  ## persons give a noisier direction, which on a simulated testlet drops
  ## one of its five items. The test and size stay those of the half-chosen
  ## set on the other half; the held-out gate judges the batch itself.
  eig_sets <- list(); eig_members <- list()
  if(isTRUE(exploratory) && length(sc$item_labels) >= 2L * minSetItems){
    half <- local({ bigIRT_local_seed(1L)
      stats::runif(length(sc$person_labels)) < .5 })
    dims <- tryCatch(bigIRT_modify_dimensions(fit, m = 2L, nsim = nsimDim, cores = cores, persons = half),
      error = function(e) NULL)
    dims_all <- if(is.null(dims)) NULL else tryCatch(bigIRT_modify_dimensions(fit, m = 2L, nsim = 0L, cores = cores),
      error = function(e) NULL)
    if(!is.null(dims)){
      J <- length(sc$item_labels)
      pick <- function(vs) { thr <- max(max(vs) / 2, 1 / sqrt(J)); sc$item_labels[vs >= thr] }
      for(k in seq_along(dims$values)){
        v <- dims$vectors[, k]
        vf <- v
        if(!is.null(dims_all)){
          cc <- as.numeric(stats::cor(v, dims_all$vectors))
          kk <- which.max(abs(cc)); vf <- sign(cc[kk]) * dims_all$vectors[, kk]
        }
        ## A set: the items loading at least half the direction's largest
        ## loading of that sign, and above the level of an even spread.
        for(sg in c(1, -1)){
          its <- pick(sg * v)
          if(length(its) >= minSetItems){
            nm <- paste0("eigen", k, if(sg > 0) "+" else "-")
            eig_sets[[nm]] <- its
            mem <- pick(sg * vf)
            eig_members[[nm]] <- if(length(mem) >= minSetItems) mem else its
          }
        }
      }
      dims$values_all <- if(is.null(dims_all)) NULL else dims_all$values
    }
  }
  gr <- NULL
  if(length(sets)){
    gr <- bigIRT_modify_groups(fit, sc, sets, cores = cores)
    if(!is.null(gr) && nrow(gr)){
      gr[, `:=`(source = sub("=.*$", "", set), level = sub("^[^=]*=", "", set))]
      gr[, p_fdr := stats::p.adjust(p, "BH")]
    }
  }
  if(length(eig_sets)){
    ge <- bigIRT_modify_groups(fit, sc, eig_sets, cores = cores, persons = !half)
    if(!is.null(ge) && nrow(ge)){
      ge[, `:=`(source = "eigen", level = set, p_fdr = stats::p.adjust(p, "BH"))]
      gr <- data.table::rbindlist(list(gr, ge), fill = TRUE)
    }
  }
  if(!is.null(gr)){
    attr(gr, "sets") <- c(sets, eig_members)
    attr(gr, "sets_tested") <- c(sets, eig_sets)
  }
  sh <- if(isTRUE(shape)) fdr(bigIRT_modify_shape(fit, cores = cores)) else NULL
  list(ability = ab, dif = di, asymptotes = as, groups = gr, dimensions = dims, shape = sh, bydim = bd)
}
