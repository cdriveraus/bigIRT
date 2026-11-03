## The direct Laplace gradient against central finite differences.
##
## Each slot carries a term whose omission is quiet: the ability_beta slot
## needs the Q H^-1 that maps the log-determinant slope through the posterior,
## and accumulates its beta prior rather than overwriting it; the corr slots
## need the mode adjoint; and the symmetrisation feeding the correlation chain
## rule must not alias in Eigen, which is invisible while every contribution
## to it is symmetric. None of these would stop a fit from running or looking
## healthy, so they are checked numerically rather than by eye.
##
## The tolerance is 1e-6 on purpose. The observed error is about 2e-8, and an
## aliased symmetrisation is worth 2.5e-4, so a looser 1e-3 would let it
## through.
skip_on_cran()
skip_if(.Machine$sizeof.pointer == 4, "32-bit")

## Assemble the pieces optimize_direct would, and return value/gradient at par.
## `paramization` is the correlation parameterisation; `state_paramization`
## exists only to build a deliberately inconsistent evaluator (see the
## cpc test below).
direct_evaluator <- function(sim, sdat_args = list(), ecorr = FALSE,
                             paramization = "normalized_chol",
                             state_paramization = paramization) {
  f <- do.call(fitIRT, utils::modifyList(list(dat = sim$dat, pl = 2, cores = 1, priors = TRUE, ebayes = FALSE,
    dropPerfectScores = FALSE, normalise = FALSE, marginalApprox = "laplace", verbose = 0,
    keepInternals = TRUE, control = irtControl(maxIter = 2)), sdat_args))
  sdat <- f$internals$sdat
  st <- bigIRT_laplace_initial_state(sdat, eps = 1e-6,
    corr_paramization = paramization)
  pp <- bigIRT_laplace_prior_mats(sdat, jitter = 1e-6)$precision_array
  lay <- bigIRT_laplace_direct_layout(sdat, estimateAbilityCorr = ecorr)
  ilay <- lay[setdiff(names(lay), c("corr", "ability_mean", "ability_beta"))]
  ctx <- bigIRT_laplace_item_context(sdat, layout = ilay)
  ctx$grain_size <- bigIRT_laplace_subject_grain(sdat$Nsubs, 1L)
  ctx$direct_layout <- lay
  ctx$estimateAbilityCorr <- ecorr
  ctx$corr_paramization <- paramization
  st$laplaceCorrParam <- state_paramization
  list(layout = lay,
       par = bigIRT_laplace_pack_direct_state(st, sdat, layout = lay),
       eval = function(v) bigIRT_laplace_direct_objective(par = v,
         state = st, sdat = sdat, prior_precision = pp,
         theta_init = st$AbilityBase, jitter = 1e-6, max_attempts = 8L,
         max_iter = 4000L, tol = 1e-13, keep_covariance = TRUE, context = ctx))
}

## Relative error of the analytic gradient against a central difference.
slot_relerr <- function(d, slots, h = 1e-5) {
  g <- d$eval(d$par)$approx_grad
  fd <- vapply(slots, function(k) {
    up <- d$par; up[k] <- up[k] + h
    dn <- d$par; dn[k] <- dn[k] - h
    (d$eval(up)$value - d$eval(dn)$value) / (2 * h)
  }, numeric(1))
  max(abs(g[slots] - fd) / pmax(1, abs(fd)))
}

test_that("direct Laplace ability_beta gradient matches finite differences", {
  set.seed(4001)
  Np <- 400
  sim <- simIRT(Nsubs = Np, Nitems = 40, Nscales = 2, NitemsAnswered = 20,
    AMean = 1, ASD = .3, BMean = 0, BSD = 1, AbilityMean = 0, AbilitySD = 1,
    logitCMean = -20, logitCSD = 0, logitDMean = 20, logitDSD = 0,
    personPreds = matrix(stats::rnorm(Np * 2), Np, 2),
    AbilityPredEffects = matrix(c(.5, -.3, .4, -.2), 2, 2))
  ## betaSD is deliberately tight: the beta prior's gradient term scales as
  ## 1/betaSD^2, so under a loose prior overwriting it would go unseen.
  d <- direct_evaluator(sim, list(personPreds = c("V1", "V2"), priors = irtPriors(betaSD = 2)))
  expect_gt(length(d$layout$ability_beta), 0L)
  expect_lt(slot_relerr(d, d$layout$ability_beta), 1e-6)
})

test_that("direct Laplace ability_beta gradient is right with correlations estimated", {
  ## Together, not separately: the beta adjoint must use the prior precision
  ## at the current correlation, not the starting one, and the difference
  ## only shows when both blocks are live and rho is away from its start.
  set.seed(4005)
  Np <- 400
  sim <- simIRT(Nsubs = Np, Nitems = 40, Nscales = 2, NitemsAnswered = 20,
    AMean = 1, ASD = .3, BMean = 0, BSD = 1, AbilityMean = 0, AbilitySD = 1,
    logitCMean = -20, logitCSD = 0, logitDMean = 20, logitDSD = 0,
    personPreds = matrix(stats::rnorm(Np * 2), Np, 2),
    AbilityPredEffects = matrix(c(.5, -.3, .4, -.2), 2, 2))
  d <- direct_evaluator(sim, list(personPreds = c("V1", "V2"), priors = irtPriors(betaSD = 2)), ecorr = TRUE)
  expect_gt(length(d$layout$corr), 0L)
  d$par[d$layout$corr] <- 0.5
  expect_lt(slot_relerr(d, d$layout$ability_beta), 1e-6)
})

test_that("direct Laplace correlation gradient matches finite differences", {
  set.seed(4002)
  sim <- simIRT(Nsubs = 500, Nitems = 45, Nscales = 3, NitemsAnswered = 24,
    AMean = 1, ASD = .3, BMean = 0, BSD = 1, AbilityMean = 0, AbilitySD = 1,
    logitCMean = -20, logitCSD = 0, logitDMean = 20, logitDSD = 0)
  d <- direct_evaluator(sim, ecorr = TRUE)
  expect_gt(length(d$layout$corr), 0L)
  ## Three scales, and away from zero correlation. At rho = 0 the prior log
  ## determinant is stationary, which zeroes two of the four contributions and
  ## would let a wrong gradient pass; aliasing in the symmetrisation also only
  ## shows up with more than one correlation parameter.
  d$par[d$layout$corr] <- seq(0.5, by = 0.2, length.out = length(d$layout$corr))
  expect_lt(slot_relerr(d, d$layout$corr), 1e-6)
})

test_that("the correlation gradient is right under the default parameterisation", {
  ## Every correlation test above uses "normalized_chol", but fitIRT's
  ## default is "cpc" (canonical partial correlations through
  ## tanh). A gradient test that skips the shipped case says nothing about
  ## it.
  set.seed(4002)
  sim <- simIRT(Nsubs = 500, Nitems = 45, Nscales = 3, NitemsAnswered = 24,
    AMean = 1, ASD = .3, BMean = 0, BSD = 1, AbilityMean = 0, AbilitySD = 1,
    logitCMean = -20, logitCSD = 0, logitDMean = 20, logitDSD = 0)
  d <- direct_evaluator(sim, ecorr = TRUE, paramization = "cpc")
  expect_equal(length(d$layout$corr), 3L)
  d$par[d$layout$corr] <- c(0.5, -0.7, 0.9)
  expect_lt(slot_relerr(d, d$layout$corr), 1e-6)
  expect_lt(slot_relerr(d, head(d$layout$A, 3L)), 1e-6)

  ## The check can fail: decode the value under one parameterisation and
  ## the gradient under the other, and it must notice.
  bad <- direct_evaluator(sim, ecorr = TRUE, paramization = "cpc",
    state_paramization = "normalized_chol")
  bad$par[bad$layout$corr] <- c(0.5, -0.7, 0.9)
  expect_gt(slot_relerr(bad, bad$layout$corr), 1e-3)
})

test_that("ability_beta and correlations together under the default parameterisation", {
  set.seed(4005)
  Np <- 400
  sim <- simIRT(Nsubs = Np, Nitems = 40, Nscales = 2, NitemsAnswered = 20,
    AMean = 1, ASD = .3, BMean = 0, BSD = 1, AbilityMean = 0, AbilitySD = 1,
    logitCMean = -20, logitCSD = 0, logitDMean = 20, logitDSD = 0,
    personPreds = matrix(stats::rnorm(Np * 2), Np, 2),
    AbilityPredEffects = matrix(c(.5, -.3, .4, -.2), 2, 2))
  d <- direct_evaluator(sim, list(personPreds = c("V1", "V2"), priors = irtPriors(betaSD = 2)),
    ecorr = TRUE, paramization = "cpc")
  d$par[d$layout$corr] <- 0.8
  expect_lt(slot_relerr(d, d$layout$corr), 1e-6)
  expect_lt(slot_relerr(d, d$layout$ability_beta), 1e-6)
})

test_that("direct Laplace item gradients match finite differences", {
  set.seed(4003)
  ip <- matrix(stats::rnorm(40 * 2, 0, .3), 40, 2)
  sim <- simIRT(Nsubs = 400, Nitems = 40, Nscales = 1, NitemsAnswered = 20,
    AMean = 1, ASD = .3, BMean = 0, BSD = 1, AbilityMean = 0, AbilitySD = 1,
    logitCMean = -20, logitCSD = 0, logitDMean = 20, logitDSD = 0,
    itemPreds = ip, BitemPredEffects = matrix(c(.8, -.5), 1, 2))
  d <- direct_evaluator(sim, list(BitemPreds = c("V1", "V2"), itemSpecificBetas = FALSE,
    priors = irtPriors(betaSD = 2)))
  expect_lt(slot_relerr(d, head(d$layout$B, 4L)), 1e-6)
  expect_lt(slot_relerr(d, head(d$layout$A, 4L)), 1e-6)
  expect_gt(length(d$layout$B_beta), 0L)
  expect_lt(slot_relerr(d, d$layout$B_beta), 1e-6)
})

test_that("direct Laplace ability_mean gradient matches finite differences", {
  ## The prior mean needs the same adjoint as the regression coefficients --
  ## it is the intercept they are measured against -- and without it this
  ## gradient is about two per cent short. The slots only exist when the
  ## ability mean is actually estimated, hence estMeans.
  set.seed(4004)
  sim <- simIRT(Nsubs = 700, Nitems = 50, Nscales = 2, NitemsAnswered = 25,
    AMean = 1, ASD = .3, BMean = 0, BSD = 1, AbilityMean = 0.4, AbilitySD = 1,
    logitCMean = -20, logitCSD = 0, logitDMean = 20, logitDSD = 0)
  d <- direct_evaluator(sim, list(estMeans = c("Ability", "A")))
  expect_gt(length(d$layout$ability_mean), 0L)
  expect_lt(slot_relerr(d, d$layout$ability_mean), 1e-6)
})

test_that("person-side gradients are right where the data curvature is clipped", {
  ## Hard items with heavy guessing give many persons a negative summed
  ## observed information, which is clipped to zero (log|H| flat). The
  ## person-side terms (ability beta, correlations) must then drop their
  ## log-determinant contributions for those persons, as the item kernel
  ## does. This only exercises anything if persons really are clipped, so
  ## that is asserted first.
  set.seed(11)
  s <- simIRT(Nsubs = 300, Nitems = 20, Nscales = 1, NitemsAnswered = 6, ASD = .3, BSD = 1,
    logitCMean = -1, logitCSD = .3)
  d <- data.table::copy(s$dat)
  d[, x := stats::rnorm(.N)]   # varies within person
  f <- suppressWarnings(fitIRT(d, pl = 3, cores = 1, verbose = 0, personPreds = "x",
    keepInternals = TRUE, control = irtControl(maxIter = 2, certify = FALSE, refine = "none")))
  sdat <- f$internals$sdat
  st <- bigIRT_laplace_initial_state(sdat, eps = 1e-6, corr_paramization = "normalized_chol")
  pp <- bigIRT_laplace_prior_mats(sdat, jitter = 1e-6)$precision_array
  built <- bigIRT_laplace_context(sdat, st, corr_paramization = "normalized_chol")
  ctx <- built$context; st <- built$state; lay <- built$layout
  d0 <- list(layout = lay, par = bigIRT_laplace_pack_direct_state(st, sdat, layout = lay),
    eval = function(v) bigIRT_laplace_direct_objective(par = v, state = st, sdat = sdat,
      prior_precision = pp, theta_init = st$AbilityBase, jitter = 1e-6, max_iter = 4000L,
      tol = 1e-13, keep_covariance = TRUE, context = ctx))
  d0$par[lay$C] <- d0$par[lay$C] + 3
  d0$par[lay$A] <- d0$par[lay$A] + 1.5
  d0$par[lay$B] <- d0$par[lay$B] + 4
  expect_gt(sum(d0$eval(d0$par)$posterior$clipped), 20)
  expect_lt(slot_relerr(d0, lay$ability_beta), 1e-6)
  expect_lt(slot_relerr(d0, head(lay$C, 3L)), 1e-6)
})

## As direct_evaluator, at any pl. At pl = 2 on 2PL data nothing reaches the C
## or D slots, and the observed Hessian and Fisher information are the same
## number, so an adjoint built on the wrong one would pass there.
direct_evaluator_pl <- function(sim, pl) {
  f <- fitIRT(dat = sim$dat, pl = pl, cores = 1, priors = TRUE, ebayes = FALSE,
    dropPerfectScores = FALSE, normalise = FALSE, marginalApprox = "laplace", verbose = 0,
    keepInternals = TRUE, control = irtControl(maxIter = 2))
  sdat <- f$internals$sdat
  st <- bigIRT_laplace_initial_state(sdat, eps = 1e-6,
    corr_paramization = "normalized_chol")
  pp <- bigIRT_laplace_prior_mats(sdat, jitter = 1e-6)$precision_array
  lay <- bigIRT_laplace_direct_layout(sdat, estimateAbilityCorr = FALSE)
  ilay <- lay[setdiff(names(lay), c("corr", "ability_mean", "ability_beta"))]
  ctx <- bigIRT_laplace_item_context(sdat, layout = ilay)
  ctx$grain_size <- bigIRT_laplace_subject_grain(sdat$Nsubs, 1L)
  ctx$direct_layout <- lay
  ctx$estimateAbilityCorr <- FALSE
  ctx$corr_paramization <- "normalized_chol"
  st$laplaceCorrParam <- "normalized_chol"
  list(layout = lay,
       par = bigIRT_laplace_pack_direct_state(st, sdat, layout = lay),
       eval = function(v) bigIRT_laplace_direct_objective(par = v,
         state = st, sdat = sdat, prior_precision = pp,
         theta_init = st$AbilityBase, jitter = 1e-6, max_attempts = 8L,
         max_iter = 4000L, tol = 1e-13, keep_covariance = TRUE, context = ctx))
}

test_that("3PL and 4PL item gradients match finite differences, 1 to 3 dimensions", {
  ## The mode adjoint applies the implicit function theorem, which needs the
  ## actual Hessian; inverting Fisher information there instead puts the
  ## 3PL and 4PL gradient off by 1e-3 to 4e-2, while the 2PL cannot see it
  ## because there the two curvatures are the same number. So this runs the
  ## C and D slots, at one to three dimensions. If it fails, something has
  ## put an expected-information quantity into log|H| or the adjoint.
  for (K in 1:3) {
    for (pl in c(3L, 4L)) {
      set.seed(5200 + 10 * K + pl)
      sim <- simIRT(Nsubs = 250, Nitems = 20 * K, Nscales = K,
        NitemsAnswered = rep(12L, K), AMean = 1, ASD = .3, BMean = 0,
        BSD = 1, logitCMean = -1.4, logitCSD = .25,
        logitDMean = if (pl >= 4) 2.5 else 20,
        logitDSD = if (pl >= 4) .25 else 0)
      d <- direct_evaluator_pl(sim, pl)
      for (nm in if (pl >= 4) c("A", "B", "C", "D") else c("A", "B", "C")) {
        slots <- d$layout[[nm]]
        if (is.null(slots) || !length(slots)) next
        expect_lt(slot_relerr(d, head(slots, 3L)), 1e-6,
                  label = sprintf("K=%d pl=%d slot=%s", K, pl, nm))
      }
    }
  }
})

test_that("the gradient is right with some abilities fixed (personDat)", {
  ## The person kernel -- whose log-determinant the value uses -- pins fixed
  ## abilities out, so the item kernel must take each person's
  ## log-determinant over the free dimensions only; over every dimension the
  ## gradient is off by order one with 40 of 150 persons fixed. The
  ## positive-semidefinite guard must likewise look at the free block only,
  ## or a fixed ability's curvature can clip it and drop a log-determinant
  ## term that is not flat; that needs two dimensions with one ability fixed
  ## for some persons. Every case has free asymptotes, covariates and an
  ## estimated ability mean, and second-order Laplace inherits the same terms.
  skip_on_cran()
  set.seed(3)
  lap_eval <- function(dat, args){
    f <- suppressWarnings(do.call(fitIRT, utils::modifyList(list(dat = dat, pl = 3, cores = 1, priors = TRUE,
      dropPerfectScores = FALSE, keepInternals = TRUE,
      control = irtControl(maxIter = 2, certify = FALSE, refine = "none")), args)))
    sdat <- f$internals$sdat
    st <- bigIRT_laplace_initial_state(sdat, eps = 1e-6, corr_paramization = "normalized_chol")
    pp <- bigIRT_laplace_prior_mats(sdat, jitter = 1e-6)$precision_array
    lay <- bigIRT_laplace_direct_layout(sdat, estimateAbilityCorr = FALSE)
    ctx <- bigIRT_laplace_item_context(sdat,
      layout = lay[setdiff(names(lay), c("corr", "ability_mean", "ability_beta"))])
    ctx$grain_size <- 16L; ctx$direct_layout <- lay; ctx$corr_paramization <- "normalized_chol"
    st$laplaceCorrParam <- "normalized_chol"
    set.seed(1)
    par <- bigIRT_laplace_pack_direct_state(st, sdat, layout = lay)
    par <- par + stats::rnorm(length(par), 0, .2)
    make <- function(l2) function(v){
      cx <- ctx; cx$laplace2 <- l2
      bigIRT_laplace_direct_objective(par = v, state = st, sdat = sdat,
        prior_precision = pp, theta_init = st$AbilityBase, jitter = 1e-6, max_iter = 4000L,
        tol = 1e-13, keep_covariance = TRUE, context = cx)
    }
    list(par = par, make = make)
  }
  relerr <- function(f, par, h = 1e-5){
    g <- f(par)$approx_grad
    fd <- vapply(seq_along(par), function(k){
      u <- par; u[k] <- u[k] + h; d <- par; d[k] <- d[k] - h
      (f(u)$value - f(d)$value) / (2 * h)
    }, numeric(1))
    max(abs(g - fd) / pmax(1, abs(fd)))
  }
  ## One dimension, 40 of 150 persons fixed.
  s1 <- simIRT(Nsubs = 150, Nitems = 15, Nscales = 1, NitemsAnswered = 12, AMean = 1.2,
    ASD = .3, BMean = 0, BSD = 1, logitCMean = -1.5, logitCSD = .3)
  d1 <- s1$dat; d1[, x := stats::rnorm(1), by = id]
  pd1 <- data.frame(id = unique(d1$id)[1:40], a = stats::rnorm(40))
  names(pd1)[2] <- as.character(unique(d1$Scale))
  ## Two dimensions: 40 persons with the first ability fixed only, 10 with both.
  s2 <- simIRT(Nsubs = 150, Nitems = 16, Nscales = 2, NitemsAnswered = 16, AMean = 1.2,
    ASD = .3, BMean = 0, BSD = 1, logitCMean = -1.5, logitCSD = .3)
  d2 <- s2$dat; d2[, x := stats::rnorm(1), by = id]
  pd2 <- data.frame(id = unique(d2$id)[1:50], a = stats::rnorm(50), b = c(rep(NA, 40), stats::rnorm(10)))
  names(pd2)[2:3] <- sort(unique(as.character(d2$Scale)))
  for(case in list(list(d = d1, pd = pd1, nm = "1D"), list(d = d2, pd = pd2, nm = "2D"))){
    e <- lap_eval(case$d, list(personDat = case$pd, personPreds = "x",
      estMeans = c("ability", "A", "C")))
    expect_lt(relerr(e$make(FALSE), e$par), 1e-5, label = paste(case$nm, "Laplace"))
    expect_lt(relerr(e$make(TRUE), e$par), 1e-5, label = paste(case$nm, "second-order Laplace"))
  }
})

test_that("laplace results do not depend on response row order", {
  ## Per-person and per-item sums must come back in level order.
  ## rowsum(reorder = FALSE) returns groups in the order they are
  ## encountered instead. Response data usually arrive sorted by person, so
  ## the two coincide for person sums; for item sums they do not, and the
  ## item information used by the empirical Bayes update would come back
  ## permuted (seen as a Schur complement with a negative eigenvalue).
  ## Shuffling the rows is the cheap way to catch a whole class of these.
  skip_on_cran()
  set.seed(5)
  sim <- simIRT(Nsubs = 400, Nitems = 30, Nscales = 2, NitemsAnswered = 15,
    AMean = 1, ASD = .3, BMean = 0, BSD = 1,
    logitCMean = -20, logitCSD = 0, logitDMean = 20, logitDSD = 0,
    personPreds = matrix(stats::rnorm(400), 400, 1),
    AbilityPredEffects = matrix(c(.5, -.3), 2, 1))
  d <- data.table::as.data.table(sim$dat)
  args <- list(pl = 2, cores = 1, priors = TRUE, personPreds = "V1",
    marginalApprox = "laplace", dropPerfectScores = FALSE, normalise = FALSE, verbose = 0,
    control = irtControl(maxIter = 25))
  fit_a <- do.call(fitIRT, c(list(dat = d), args))
  set.seed(9)
  fit_b <- do.call(fitIRT, c(list(dat = d[sample(.N)]), args))
  expect_equal(fit_a$optim$logLik, fit_b$optim$logLik, tolerance = 1e-8)
  expect_equal(as.numeric(fit_a$pars$Abilitybeta),
               as.numeric(fit_b$pars$Abilitybeta), tolerance = 1e-6)
  expect_equal(sort(as.numeric(fit_a$pars$B)),
               sort(as.numeric(fit_b$pars$B)), tolerance = 1e-6)
})
