## irtControl settings, each followed to the code it steers. A setting that
## is accepted and never reaches its consumer is what this guards against, so
## every check compares a fit with the setting against one without and
## asserts the difference the setting must make. A session that sets one as
## an options(bigIRT.*) value is stopped rather than silently ignored.

quiet_fit <- function(...) suppressWarnings(suppressMessages(fitIRT(..., cores = 1, verbose = 0)))

test_that("a session still setting a removed option is stopped, not ignored", {
  set.seed(1)
  s <- simIRT(Nsubs = 60, Nitems = 6)
  withr::local_options(bigIRT.corr_max = .5)
  expect_error(fitIRT(s$dat, pl = 2, cores = 1), "bigIRT.corr_max: now irtControl\\(corrMax")
  withr::local_options(bigIRT.corr_max = NULL, bigIRT.agq_metric = "fisher")
  expect_error(fitIRT(s$dat, pl = 2, cores = 1), "bigIRT.agq_metric: now nothing")
  expect_error(scoreTest(NULL, NULL), "bigIRT.agq_metric")
})

test_that("the quadrature settings reach the rule the refinement uses", {
  skip_on_cran()
  ## The three-way correction, at four dimensions.
  set.seed(2)
  s4 <- simIRT(Nsubs = 150, Nitems = 4, Nscales = 4, NitemsAnswered = rep(4L, 4))
  ctl <- function(...) irtControl(refine = "agq", agqNodes = 2L, maxIter = 2L, certify = FALSE, ...)
  with3 <- quiet_fit(s4$dat, pl = 2, control = ctl())
  no3 <- quiet_fit(s4$dat, pl = 2, control = ctl(agqNodes3 = 0L))
  expect_match(with3$laplaceStatus$refine$nodes, "\\+t3")
  expect_false(grepl("+t", no3$laplaceStatus$refine$nodes, fixed = TRUE))
  ## The quasi-Monte Carlo scale, at one dimension: 9 nodes against 4 points
  ## puts the rule on points.
  set.seed(3)
  s1 <- simIRT(Nsubs = 150, Nitems = 10)
  q <- function(...) quiet_fit(s1$dat, pl = 2, control = irtControl(refine = "agq", agqNodes = 9L,
    agqPoints = 4L, maxIter = 2L, certify = FALSE, ...))
  expect_match(q()$laplaceStatus$refine$nodes, "^qmc4x1\\.1")
  expect_match(q(agqInflate = 1.5)$laplaceStatus$refine$nodes, "^qmc4x1\\.5")
})

test_that("the second-order floor reaches the correction", {
  skip_on_cran()
  ## In the 2PL the observed curvature is the Fisher information, so a floor
  ## of twice it binds at every response and must move the objective.
  set.seed(4)
  s <- simIRT(Nsubs = 300, Nitems = 10)
  f <- function(k) quiet_fit(s$dat, pl = 2,
    control = irtControl(refine = "laplace2", laplace2Floor = k, certify = FALSE))
  expect_gt(abs(as.numeric(logLik(f(2))) - as.numeric(logLik(f(0)))), 1e-3)
})

test_that("the correlation bound and metric settings reach the optimiser", {
  skip_on_cran()
  set.seed(5)
  s <- simIRT(Nsubs = 400, Nitems = 8, Nscales = 2, NitemsAnswered = c(8L, 8L),
    AbilityCorr = matrix(c(1, .8, .8, 1), 2), logitCMean = -20, logitCSD = 0)
  fit <- function(...) suppressMessages(fitIRT(s$dat, pl = 2, cores = 1, verbose = 0,
    estimateAbilityCorr = TRUE, control = irtControl(certify = FALSE, ...)))
  expect_warning(capped <- fit(corrMax = .3), "bound the estimator holds it within \\(0.3")
  expect_lte(abs(capped$abilityPrior$corr[1, 2]), .3 + 1e-8)
  free <- suppressWarnings(fit())
  expect_gt(free$abilityPrior$corr[1, 2], .5)
  ## The correlation block by differences takes a different path from the
  ## closed form: after three iterations the two are not at the same point.
  an <- suppressWarnings(fit(maxIter = 3L))
  fd <- suppressWarnings(fit(maxIter = 3L, corrMetric = "fd"))
  expect_false(identical(an$optim$par, fd$optim$par))
  ## A dense-metric limit of one parameter puts a small fit on the
  ## block-diagonal metric.
  expect_identical(free$laplaceStatus$optimizer_metric, "dense")
  bd <- suppressWarnings(fit(metricDenseMax = 1L))
  expect_identical(bd$laplaceStatus$optimizer_metric, "blockdiag")
})

test_that("the run-off and certificate settings reach the screen and the certificate", {
  skip_on_cran()
  set.seed(6)
  s <- simIRT(Nsubs = 300, Nitems = 10)
  f <- quiet_fit(s$dat, pl = 2, control = irtControl(runawaySlope = 7, runawayProbeItems = 3L))
  expect_identical(f$prepared$runawaySlope, 7)
  expect_identical(f$prepared$runawayProbeItems, 3L)
  expect_identical(bigIRT_runaway_slope(f$prepared), 7)
  ## Every loading's transform has a slope below 1, so a saturation floor of
  ## 1 names them all; the default floor names none.
  d <- quiet_fit(s$dat, pl = 2)
  expect_length(d$laplaceStatus$certificate$saturated, 0L)
  sat <- quiet_fit(s$dat, pl = 2, control = irtControl(saturationFloor = 1))
  expect_gt(length(sat$laplaceStatus$certificate$saturated), 0L)
})

test_that("empirical-Bayes rounds are refined or not as asked", {
  skip_on_cran()
  set.seed(7)
  s <- simIRT(Nsubs = 300, Nitems = 12, logitCMean = -1.5, logitCSD = .3)
  f <- function(r) quiet_fit(s$dat, pl = 3, ebayes = TRUE,
    control = irtControl(ebayesIter = 2L, ebayesRefine = r, certify = FALSE))
  expect_false(identical(f(TRUE)$optim$par, f(FALSE)$optim$par))
})
