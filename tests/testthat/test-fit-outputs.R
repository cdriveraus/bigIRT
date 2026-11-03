## Smaller properties of fitIRT's output: labels, refusals and divisors that
## are easy to get quietly wrong.

test_that("normalise = TRUE keeps item labels at K > 1 and refuses standard errors", {
  skip_on_cran()
  set.seed(3)
  s <- simIRT(Nsubs = 300, Nitems = 10, Nscales = 2, NitemsAnswered = 10, ASD = .3, BSD = 1,
    logitCMean = -20, logitCSD = 0)
  f0 <- fitIRT(s$dat, pl = 2, cores = 1, verbose = 0, control = irtControl(refine = "none"))
  f1 <- fitIRT(s$dat, pl = 2, cores = 1, verbose = 0, normalise = TRUE,
    control = irtControl(refine = "none"))
  ## pars$B keeps its shape and item names: as an unnamed vector, everything
  ## reading it would label the items 1..J.
  expect_identical(dim(f1$pars$B), dim(f0$pars$B))
  expect_identical(rownames(f1$pars$B), rownames(f0$pars$B))
  expect_identical(dimnames(f1$pars$A), dimnames(f0$pars$A))
  ## Standard errors are refused: they describe the optimiser's metric, and
  ## would read as identical to the unnormalised fit's while the loadings
  ## have moved.
  expect_false(isTRUE(all.equal(f1$itemPars$A, f0$itemPars$A)))
  expect_error(itemInformation(f1), "normalise = TRUE")
  ## What does not depend on the metric still works.
  expect_equal(attr(logLik(f1), "df"), attr(logLik(f0), "df"), tolerance = 1e-6)
})

test_that("estMeans rejects unknown entries and the unidentified pair", {
  set.seed(4)
  s <- simIRT(Nsubs = 80, Nitems = 8, Nscales = 1, logitCMean = -20, logitCSD = 0)
  expect_error(fitIRT(s$dat, pl = 2, cores = 1, verbose = 0, estMeans = c("A", "b")), "'b'")
  expect_error(fitIRT(s$dat, pl = 2, cores = 1, verbose = 0, estMeans = c("ability", "B")),
    "location")
  ## With an anchor the pair is identified.
  anchor <- data.frame(Item = "1", B = 0)
  expect_silent(suppressWarnings(fitIRT(s$dat, pl = 2, cores = 1, verbose = 0,
    estMeans = c("ability", "B"), itemDat = anchor)))
})

test_that("standardised ability effects use the latent SD, not the shrunk estimates'", {
  skip_on_cran()
  ## Few responses a person, so the point estimates are strongly shrunk.
  set.seed(5)
  N <- 2000
  x <- stats::rnorm(N)
  s <- simIRT(Nsubs = N, Nitems = 30, Nscales = 1, NitemsAnswered = 8, ASD = .2, BSD = 1,
    logitCMean = -20, logitCSD = 0, personPreds = matrix(x), AbilityPredEffects = matrix(.6))
  f <- fitIRT(s$dat, pl = 2, cores = 1, verbose = 0, personPreds = "V1")
  truth <- .6 * sd(x) / sd(s$Ability[, 1])
  ## Dividing by the SD of the shrunk estimates would give about truth / .8.
  expect_lt(abs(as.numeric(f$covariateEffects$AbilityStd) - truth), .06)
})
