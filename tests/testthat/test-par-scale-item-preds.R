## The optimiser's coordinates for an item-covariate coefficient are meant to
## be divided by that covariate's SD (bigIRT_laplace_par_scale). sdat holds the
## covariates by column index and itemPreds without dimnames, so the lookup by
## name never matched and every SD was taken as 1, until November 2026.

par_scale_fit <- function(mult){
  set.seed(1102)
  sim <- simIRT(Nsubs = 200, Nitems = 16, Nscales = 1, ASD = .2, BSD = 1,
    logitCMean = -20, logitCSD = 0)
  d <- data.table::copy(sim$dat)
  set.seed(7)
  d[, x := rbinom(.N, 1, .5) * mult]
  fitIRT(d, pl = 2, cores = 1, verbose = 0, BitemPreds = "x")
}

test_that("item-covariate coordinates are scaled by the covariate's SD", {
  skip_on_cran()
  f1 <- par_scale_fit(1)
  f10 <- par_scale_fit(10)
  scale_of <- function(f){
    lay <- bigIRT:::bigIRT_laplace_direct_layout(f$prepared, estimateAbilityCorr = FALSE)
    bigIRT:::bigIRT_laplace_par_scale(f$prepared, lay)[lay$B_beta]
  }
  s1 <- scale_of(f1); s10 <- scale_of(f10)
  expect_length(s1, 1L)
  expect_equal(s10, s1 / 10, tolerance = 1e-8)
  expect_equal(s1, sqrt(1 / f1$prepared$Nitems) / sd(f1$prepared$itemPreds[, 1]),
    tolerance = 1e-8)

  ## And the fit itself is equivariant: ten times the covariate, a tenth of
  ## the coefficient, the same everything else.
  expect_equal(as.numeric(f10$pars$Bbeta), as.numeric(f1$pars$Bbeta) / 10, tolerance = 1e-3)
  expect_equal(f10$itemPars$A, f1$itemPars$A, tolerance = 1e-3)
})
