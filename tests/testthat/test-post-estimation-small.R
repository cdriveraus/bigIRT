## Small post-estimation defects (November 2026): vcov's shape, IRTcurve's
## return when plotting, glanceIRT's information criteria, and the RNG state
## after a seeded call.

test_that("vcov(what = 'item') is a named matrix over the free item parameters", {
  skip_on_cran()
  set.seed(1)
  s <- simIRT(Nsubs = 200, Nitems = 8, Nscales = 1, ASD = .3, BSD = 1,
    logitCMean = -20, logitCSD = 0)
  f <- fitIRT(s$dat, pl = 2, cores = 1, verbose = 0)
  ii <- itemInformation(f)
  v <- vcov(f)
  expect_equal(dim(v), c(16L, 16L))
  expect_true(all(c("B[1]", "A[1]", "B[8]") %in% rownames(v)))
  expect_equal(sqrt(Matrix::diag(v))[c("B[3]", "A[3]")],
    c(ii$se[3, "B"], ii$se[3, "A"]), check.attributes = FALSE)
  ## Block diagonal: nothing between items.
  expect_equal(as.numeric(v["B[1]", "B[2]"]), 0)
})

test_that("IRTcurve returns its curves when it plots", {
  pdf(NULL); on.exit(grDevices::dev.off())
  p <- IRTcurve(A = c(1, 2), B = c(0, 1), theta = c(-1, 0, 1), plot = TRUE)
  expect_equal(dim(p), c(3L, 2L))
  expect_equal(p, IRTcurve(A = c(1, 2), B = c(0, 1), theta = c(-1, 0, 1), plot = FALSE))
})

test_that("glanceIRT's AIC and BIC agree with AIC() and BIC()", {
  skip_on_cran()
  set.seed(2)
  s <- simIRT(Nsubs = 150, Nitems = 8, Nscales = 1, logitCMean = -20, logitCSD = 0)
  f <- fitIRT(s$dat, pl = 2, cores = 1, verbose = 0)
  g <- glanceIRT(f)
  expect_equal(g$AIC, AIC(f))
  expect_equal(g$BIC, BIC(f))
})

test_that("a seeded call leaves the caller's RNG where it was", {
  seeded <- function(seed){ bigIRT:::bigIRT_local_seed(seed); stats::runif(1) }
  set.seed(42); before <- .Random.seed
  a <- seeded(7); b <- seeded(7)
  expect_identical(a, b)
  expect_identical(.Random.seed, before)
  ## Inside local(), as improveModel uses it.
  set.seed(43); before <- .Random.seed
  x <- local({ bigIRT:::bigIRT_local_seed(7); stats::runif(1) })
  expect_identical(x, a)
  expect_identical(.Random.seed, before)
  ## A NULL seed leaves the RNG alone.
  set.seed(44); r1 <- { bigIRT:::bigIRT_local_seed(NULL); stats::runif(1) }
  set.seed(44); expect_identical(stats::runif(1), r1)
})

test_that("looIRT with a seed does not move the global RNG", {
  skip_on_cran()
  skip_if_not_installed("loo")
  set.seed(3)
  s <- simIRT(Nsubs = 100, Nitems = 8, Nscales = 1, logitCMean = -20, logitCSD = 0)
  f <- fitIRT(s$dat, pl = 2, cores = 1, verbose = 0,
    control = irtControl(keepCovariance = TRUE))
  set.seed(99); before <- .Random.seed
  suppressWarnings(looIRT(f, draws = 20L, seed = 5))
  expect_identical(.Random.seed, before)
})
