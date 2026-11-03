## What irtControl(refine = "auto") finishes a two-parameter fit on, by
## dimension: nothing at K = 1, quadrature at K = 2 and 3, second-order
## Laplace beyond. Second-order Laplace is cheaper at K = 2-3, but with few
## responses per person and dimension it sits measurably off the quadrature
## optimum, and in 2 to 4 per cent of the paper's three-dimensional fits
## (paper/Submission2, Study 2) it certifies a spurious optimum with one item
## at a discrimination of 4 to 10.
skip_on_cran()
auto_fit <- function(K, refine = "auto", seed = 3100 + K) {
  set.seed(seed)
  s <- simIRT(Nsubs = 200, Nitems = 6 * K, Nscales = K, NitemsAnswered = rep(4L, K), BSD = 1)
  suppressWarnings(fitIRT(s$dat, pl = 2, cores = 1, verbose = 0, dropPerfectScores = FALSE,
    control = irtControl(refine = refine)))
}

test_that("auto finishes a 2PL by quadrature at two and three dimensions", {
  for(K in 2:3) {
    st <- auto_fit(K)$laplaceStatus
    expect_identical(st$marginal, "agq", label = sprintf("K = %d marginal", K))
    expect_false(isTRUE(st$refine$reverted))
  }
})

test_that("auto at three dimensions is the explicit quadrature fit", {
  a <- auto_fit(3L); q <- auto_fit(3L, refine = "agq")
  expect_equal(a$itemPars, q$itemPars, tolerance = 1e-10)
  expect_equal(as.numeric(logLik(a)), as.numeric(logLik(q)), tolerance = 1e-10)
})

test_that("auto leaves the one-dimensional 2PL on Laplace and uses second-order Laplace beyond three", {
  expect_identical(auto_fit(1L)$laplaceStatus$marginal, "laplace")
  expect_identical(auto_fit(4L)$laplaceStatus$marginal, "laplace2")
})
