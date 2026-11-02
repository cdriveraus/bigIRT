## The Laplace gradient where the data curvature is partially clipped.
##
## A person's curvature W is clipped to positive semidefinite when it is not,
## and with only some eigenvalues negative (K >= 2) log|P0 + clip(W)| still
## depends on the item parameters through the rest. Until November 2026 the
## gradient zeroed that person's whole log-determinant contribution, which is
## exact only when every eigenvalue is clipped. 3PL respondents who guess
## right on items far beyond them produce the partial case readily; on the
## design below the item gradient then missed central differences by 3e-4 and
## the correlation gradient by 55 per cent. The clip's own derivative
## (bigirt_clip_inverses, src/laplace_backend.cpp) brings every block back to
## the 1e-7 of an unclipped fit.
skip_on_cran()

## Two-dimensional 3PL (or 4PL) data in which persons 1-40 answer every
## dimension-1 item correctly, evaluated at item parameters that make those
## items hard with a high lower asymptote: hundreds of partially clipped
## person-evaluations.
clip_design <- function(pl = 3L, preds = FALSE, fixed = FALSE, ecorr = TRUE, est_mean = FALSE){
  set.seed(7)
  N <- 300
  s <- simIRT(Nsubs = N, Nitems = 10, Nscales = 2, NitemsAnswered = c(10L, 10L),
    AMean = 1.2, ASD = .2, BMean = 0, BSD = 1, logitCMean = -1, logitCSD = .2,
    logitDMean = if(pl >= 4) 2.5 else 20, logitDSD = if(pl >= 4) .3 else 0)
  d <- data.table::as.data.table(s$dat)
  d[id <= 40 & Scale == 1, score := 1L]
  args <- list(dat = d, pl = pl, cores = 1, priors = TRUE, ebayes = FALSE,
    dropPerfectScores = FALSE, normalise = FALSE, verbose = 0, keepInternals = TRUE,
    estimateAbilityCorr = ecorr,
    control = irtControl(maxIter = 2, certify = FALSE, refine = "none"))
  if(preds){
    d[, xb := stats::rnorm(1), by = id]          # constant within person
    d[, xw := stats::rnorm(.N)]                  # varies within person
    args$dat <- d; args$personPreds <- c("xb", "xw")
  }
  if(est_mean) args$estMeans <- c("A", "C", "D", "ability")
  if(fixed){
    ## Dimension 2 fixed for half of the clipped persons and some others.
    ids <- c(seq(1, 40, 2), 101:120)
    args$personDat <- data.frame(id = ids, `1` = NA_real_, `2` = stats::rnorm(length(ids)),
      check.names = FALSE)
  }
  f <- suppressWarnings(do.call(fitIRT, args))
  sdat <- f$internals$sdat
  B <- asNamespace("bigIRT")
  st <- B$bigIRT_laplace_initial_state(sdat, eps = 1e-6, corr_paramization = "cpc")
  ## Jitter 1e-8 rather than the fits' 1e-6: the regularised precision puts an
  ## O(jitter) gap between value and gradient on some slots (1.3e-6 relative
  ## on one within-person coefficient at 1e-6, 5e-8 at 1e-8, clipped or not),
  ## which would otherwise sit on this test's threshold.
  pp <- B$bigIRT_laplace_prior_mats(sdat, jitter = 1e-8)$precision_array
  built <- B$bigIRT_laplace_context(sdat, st, estimateAbilityCorr = ecorr, corr_paramization = "cpc")
  L <- built$layout
  par <- B$bigIRT_laplace_pack_direct_state(built$state, sdat, layout = L)
  par[L$B[1:10]] <- 3; par[L$C[1:10]] <- 2.2
  if(length(L$ability_beta)) par[L$ability_beta] <- c(.3, -.2, .2, -.1)[seq_along(L$ability_beta)]
  ev <- function(v) B$bigIRT_laplace_direct_objective(par = v, state = built$state, sdat = sdat,
    prior_precision = pp, theta_init = built$state$AbilityBase, jitter = 1e-8, max_attempts = 8L,
    max_iter = 4000L, tol = 1e-13, keep_covariance = TRUE, context = built$context)
  list(layout = L, par = par, ev = ev)
}

## Relative error against central differences, over `slots`, and the number
## of partially clipped person-evaluations at the point.
check_slots <- function(d, slots, h = 1e-5){
  B <- asNamespace("bigIRT")
  B$bigIRT_laplace_clip_counts(reset = TRUE)
  g <- d$ev(d$par)$approx_grad
  partial <- B$bigIRT_laplace_clip_counts(reset = TRUE)[["partial"]]
  fd <- vapply(slots, function(k){
    up <- d$par; up[k] <- up[k] + h; dn <- d$par; dn[k] <- dn[k] - h
    (d$ev(up)$value - d$ev(dn)$value) / (2 * h)
  }, numeric(1))
  list(err = max(abs(g[slots] - fd) / pmax(1, abs(fd))), partial = partial)
}

test_that("the 3PL item and correlation gradients are exact under partial clipping", {
  d <- clip_design()
  for(b in c("A", "B", "C", "corr")){
    r <- check_slots(d, head(d$layout[[b]], 6L))
    expect_gt(r$partial, 50L)
    expect_lt(r$err, 1e-6, label = paste(b, "relative error"))
  }
})

test_that("the upper asymptote's gradient is exact under partial clipping", {
  d <- clip_design(pl = 4L)
  r <- check_slots(d, head(d$layout$D, 6L))
  expect_gt(r$partial, 50L)
  expect_lt(r$err, 1e-6)
})

test_that("the ability-side gradients are exact under partial clipping", {
  ## Between- and within-person covariates (the within one runs through the
  ## fused person/beta kernel), and the ability mean estimated.
  d <- clip_design(preds = TRUE, est_mean = TRUE)
  for(b in c("ability_beta", "ability_mean", "corr")){
    r <- check_slots(d, d$layout[[b]])
    expect_gt(r$partial, 50L)
    expect_lt(r$err, 1e-6, label = paste(b, "relative error"))
  }
})

test_that("partially fixed persons keep the clip derivative on their free dimension", {
  d <- clip_design(fixed = TRUE)
  for(b in c("A", "B", "C", "corr")){
    r <- check_slots(d, head(d$layout[[b]], 6L))
    expect_lt(r$err, 1e-6, label = paste(b, "relative error"))
  }
})
