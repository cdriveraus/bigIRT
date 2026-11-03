skip_on_cran()
skip_if(.Machine$sizeof.pointer == 4, "32-bit")

## What the loading arguments become in the prepared data. Two optimiser
## iterations of the joint-MAP estimator are enough to build it; the
## estimates themselves are not under test here.
quick_fit <- function(...) suppressWarnings(fitIRT(..., marginalApprox = "map",
  control = irtControl(maxIter = 2, certify = FALSE)))

test_that("legacy scale bridge builds one-hot loading standata", {
  set.seed(11)
  sim <- simIRT(Nsubs = 80, Nitems = 5, Nscales = 2, NitemsAnswered = 5)
  fit <- quick_fit(
    sim$dat,
    pl = 2,
    cores = 1,
    priors = TRUE,
    ebayes = FALSE,
    dropPerfectScores = FALSE,
    normalise = FALSE
  )

  items <- sim$dat[!duplicated(Item), .(Item, Scale)][order(Item)]
  nitems <- nrow(items)
  nscales <- length(unique(sim$dat$Scale))
  idx <- function(itemi, scalei) as.integer((itemi - 1) * nscales + scalei)

  expect_equal(fit$prepared$NitemScales, as.integer(nitems * nscales))
  expect_equal(fit$prepared$NfixedA, as.integer(nitems * (nscales - 1)))
  expect_equal(length(fit$prepared$fixedAlog), nitems * nscales)
  expect_equal(dim(fit$pars$A), c(nitems, nscales))

  for(i in seq_len(nitems)){
    active_scale <- items$Scale[i]
    expect_equal(fit$prepared$fixedAlog[idx(i, active_scale)], 0L)
    inactive <- setdiff(seq_len(nscales), active_scale)
    for(si in inactive){
      expect_equal(fit$prepared$fixedAlog[idx(i, si)], 1L)
      expect_equal(fit$prepared$Adata[idx(i, si)], 0, tolerance = 1e-12)
    }
  }
})

test_that("custom loadings support mixed fixed/free entries", {
  set.seed(12)
  sim <- simIRT(Nsubs = 60, Nitems = 4, Nscales = 2, NitemsAnswered = 4)
  items <- sim$dat[!duplicated(Item), .(Item, Scale)][order(Item)]
  scale_levels <- sort(unique(sim$dat$Scale))
  nitems <- nrow(items)
  nscales <- length(scale_levels)

  loadings <- matrix(NA_real_, nrow = nitems, ncol = nscales)
  rownames(loadings) <- as.character(items$Item)
  colnames(loadings) <- as.character(scale_levels)
  loadings[1, 1] <- 0.7
  loadings[1, 2] <- 0.2
  loadings[2, 2] <- 0.0
  loadings[5, 1] <- 0.33
  loadings[4, 2] <- 0.5

  loadingsFixed <- matrix(NA, nrow = nitems, ncol = nscales)
  rownames(loadingsFixed) <- rownames(loadings)
  colnames(loadingsFixed) <- colnames(loadings)
  loadingsFixed[4, 2] <- FALSE
  loadingsFixed[5, 1] <- TRUE

  fit <- quick_fit(
    sim$dat,
    pl = 2,
    cores = 1,
    priors = TRUE,
    ebayes = FALSE,
    dropPerfectScores = FALSE,
    normalise = FALSE,
    loadings = loadings,
    loadingsFixed = loadingsFixed
  )

  idx <- function(itemi, scalei) as.integer((itemi - 1) * nscales + scalei)
  expect_equal(dim(fit$pars$A), c(nitems, nscales))
  expect_equal(fit$prepared$fixedAlog[idx(1, 1)], 1L)
  expect_equal(fit$prepared$fixedAlog[idx(1, 2)], 1L)
  expect_equal(fit$prepared$fixedAlog[idx(2, 2)], 1L)
  expect_equal(fit$prepared$fixedAlog[idx(5, 1)], 1L)
  expect_equal(fit$prepared$fixedAlog[idx(4, 2)], 0L)

  expect_equal(fit$prepared$Adata[idx(1, 1)], 0.7, tolerance = 1e-12)
  expect_equal(fit$prepared$Adata[idx(1, 2)], 0.2, tolerance = 1e-12)
  expect_equal(fit$prepared$Adata[idx(2, 2)], 0.0, tolerance = 1e-12)
  expect_equal(fit$prepared$Adata[idx(5, 1)], 0.33, tolerance = 1e-12)
  expect_equal(fit$prepared$Adata[idx(4, 2)], -99, tolerance = 1e-12)

  expect_true(all(c("A", "A_1", "A_2") %in% colnames(fit$itemPars)))
})

## Fitting with them.

test_that("runtime fit supports legacy multi-scale loading bridge", {
  set.seed(101)
  sim <- simIRT(
    Nsubs = 40,
    Nitems = 4,
    Nscales = 2,
    NitemsAnswered = 4,
    ASD = 0.1,
    AMean = 1,
    BSD = 0.7,
    BMean = 0,
    logitCSD = 0,
    logitCMean = -20
  )

  fit <- fitIRT(
    sim$dat,
    pl = 2,
    cores = 1,
    priors = TRUE,
    ebayes = FALSE,
    dropPerfectScores = FALSE,
    normalise = FALSE,
    verbose = 0
  )

  nitems <- nrow(sim$dat[!duplicated(Item), .(Item)])
  nscales <- length(unique(sim$dat$Scale))
  expect_equal(dim(fit$pars$A), c(nitems, nscales))
  expect_equal(fit$prepared$NitemScales, as.integer(nitems * nscales))
})

test_that("runtime fit supports custom mixed fixed/free loadings", {
  set.seed(102)
  sim <- simIRT(
    Nsubs = 40,
    Nitems = 4,
    Nscales = 2,
    NitemsAnswered = 4,
    ASD = 0.1,
    AMean = 1,
    BSD = 0.7,
    BMean = 0,
    logitCSD = 0,
    logitCMean = -20
  )

  items <- sim$dat[!duplicated(Item), .(Item)][order(Item)]
  scales <- sort(unique(sim$dat$Scale))
  nitems <- nrow(items)
  nscales <- length(scales)
  idx <- function(itemi, scalei) as.integer((itemi - 1) * nscales + scalei)

  loadings <- matrix(NA_real_, nrow = nitems, ncol = nscales)
  rownames(loadings) <- as.character(items$Item)
  colnames(loadings) <- as.character(scales)
  loadings[1, 1] <- 0.8
  loadings[1, 2] <- 0.1
  loadings[2, 2] <- 0.0
  loadings[4, 2] <- 0.6

  loadingsFixed <- matrix(NA, nrow = nitems, ncol = nscales)
  rownames(loadingsFixed) <- rownames(loadings)
  colnames(loadingsFixed) <- colnames(loadings)
  loadingsFixed[4, 2] <- FALSE

  fit <- fitIRT(
    sim$dat,
    pl = 2,
    cores = 1,
    priors = TRUE,
    ebayes = FALSE,
    dropPerfectScores = FALSE,
    normalise = FALSE,
    verbose = 0,
    loadings = loadings,
    loadingsFixed = loadingsFixed
  )

  expect_equal(dim(fit$pars$A), c(nitems, nscales))
  expect_equal(fit$prepared$fixedAlog[idx(1, 1)], 1L)
  expect_equal(fit$prepared$fixedAlog[idx(1, 2)], 1L)
  expect_equal(fit$prepared$fixedAlog[idx(2, 2)], 1L)
  expect_equal(fit$prepared$fixedAlog[idx(4, 2)], 0L)
  expect_true(all(c("A", "A_1", "A_2") %in% colnames(fit$itemPars)))
})

test_that("runtime laplace fit exposes row-effective outputs", {
  set.seed(103)
  sim <- simIRT(
    Nsubs = 24,
    Nitems = 4,
    Nscales = 2,
    NitemsAnswered = 4,
    ASD = 0.1,
    AMean = 1,
    BSD = 0.7,
    BMean = 0,
    logitCSD = 0,
    logitCMean = -20
  )

  fit <- fitIRT(sim$dat, pl = 2, cores = 1, priors = TRUE, ebayes = FALSE,
    marginalApprox = "laplace", dropPerfectScores = FALSE, normalise = FALSE, verbose = 0,
    control = irtControl(maxIter = 1))

  expectedRowEff <- c("b_row", "c_row", "d_row", "eta_row", "row_loadings")
  expect_true(
    all(expectedRowEff %in% names(fit$pars)),
    info = paste(
      "Missing row-effective generated quantities on fitted pars:",
      paste(setdiff(expectedRowEff, names(fit$pars)), collapse = ", ")
    )
  )
  expect_equal(length(fit$pars$b_row), fit$prepared$Nobs)
  expect_equal(dim(fit$pars$row_loadings), c(fit$prepared$Nobs, fit$prepared$Nscales))
  expect_true(!is.null(fit$rowEffective))
  expect_equal(length(fit$rowEffective$b), fit$prepared$Nobs)
  expect_equal(dim(fit$rowEffective$loadings), c(fit$prepared$Nobs, fit$prepared$Nscales))
  ## Person precision is stored one K by K block per subject, so for a
  ## two-dimensional fit it is a 2 x 2 x Nsubs array and is.matrix is FALSE.
  ## That is the shape the rest of the package relies on -- the normalisation
  ## step rotates it as precision[,,ii], and precision_chol and
  ## logdet_precision are indexed to match -- so the dimensions are asserted
  ## directly rather than through is.matrix, which only held back when a
  ## single dimension collapsed the array to two.
  expect_equal(dim(fit$personPosterior$precision),
               c(fit$prepared$Nscales, fit$prepared$Nscales, fit$prepared$Nsubs))
  expect_true(is.array(fit$personPosterior$covariance) || is.null(fit$personPosterior$covariance))
})
