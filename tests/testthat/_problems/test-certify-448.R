# Extracted from test-certify.R:448

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "bigIRT", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
skip_on_cran()
skip_if(.Machine$sizeof.pointer == 4, "32-bit")
direct_fit <- function(sim, pl, ecorr = FALSE, priors = TRUE, modify = identity,
                       certify = list(route = "fast", tolerance = 1e-3), tol = 1e-4,
                       corr_max = .999){
  f <- suppressWarnings(fitIRT(sim$dat, pl = pl, cores = 1, priors = priors, ebayes = FALSE,
    dropPerfectScores = FALSE, normalise = FALSE, marginalApprox = "laplace", verbose = 0,
    keepInternals = TRUE, estimateAbilityCorr = ecorr,
    control = irtControl(maxIter = 2, certify = FALSE)))
  sdat <- f$internals$sdat
  st <- modify(bigIRT:::bigIRT_laplace_initial_state(sdat, eps = 1e-6,
    corr_paramization = "cpc"))
  pp <- bigIRT:::bigIRT_laplace_prior_mats(sdat, jitter = 1e-6)$precision_array
  bigIRT:::bigIRT_laplace_optimize_direct(state = st, sdat = sdat, prior_precision = pp,
    niter = 200L, tol = tol, jitter = 1e-6, person_tol = 1e-6, keep_covariance = TRUE,
    cores = 1L, estimateAbilityCorr = ecorr, corr_paramization = "cpc",
    certify = certify, corr_max = corr_max)
}
fit3 <- local({
  set.seed(3)
  s <- simIRT(Nsubs = 800, Nitems = 15, Nscales = 1, AMean = 1.2, ASD = .3,
    BMean = 0, BSD = 1, logitCMean = -1.4, logitCSD = .25)
  list(sim = s, fit = fitIRT(s$dat, pl = 3L, marginalApprox = "laplace", cores = 1L,
    ebayes = FALSE, keepInternals = TRUE, dropPerfectScores = FALSE,
    control = irtControl(certify = "exact")))
})

# test -------------------------------------------------------------------------
expect_message(f <- fitIRT(fit3$sim$dat, pl = 3L, marginalApprox = "laplace", cores = 1L,
    ebayes = FALSE, dropPerfectScores = FALSE, control = irtControl(certify = "exact", certifyBudget = 1e-6)),
    "not certified: the exact curvature would need")
ce <- f$laplaceStatus$certificate
expect_equal(ce$status, "skipped")
expect_true(is.na(ce$converged))
expect_equal(f$laplaceStatus$reason, "predicted_gain")
expect_true(f$laplaceStatus$converged)
expect_lt(ce$evaluations, 5L)
off <- fitIRT(fit3$sim$dat, pl = 3L, marginalApprox = "laplace", cores = 1L, ebayes = FALSE,
    dropPerfectScores = FALSE, control = irtControl(certify = FALSE))
expect_null(off$laplaceStatus$certificate)
expect_error(fitIRT(fit3$sim$dat, pl = 3L, marginalApprox = "laplace", cores = 1L,
    control = irtControl(certify = "yes")), "laplaceCertify must be")
