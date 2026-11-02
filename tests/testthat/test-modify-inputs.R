## improveModel's inputs: missing covariates are refused up front, and the
## checkpoint fingerprint notices when the data or the build are not the ones
## a step was made from.

test_that("improveModel refuses covariates with missing values before fitting anything", {
  set.seed(1102)
  sim <- simIRT(Nsubs = 60, Nitems = 8, Nscales = 1, logitCMean = -20, logitCSD = 0)
  d <- data.table::copy(sim$dat)
  d[, g := rbinom(.N, 1, .5)][sample(.N, 5), g := NA]
  expect_error(improveModel(d, responseCovariates = "g", verbose = FALSE),
    "complete covariates.*g \\(5 rows\\)")
})

test_that("the checkpoint fingerprint changes with the data's content", {
  dg <- bigIRT:::bigIRT_modify_data_digest
  d <- data.table::data.table(id = rep(c("a", "b", "c"), each = 4), Item = rep(1:4, 3),
    score = c(1, 0, 1, 1, 0, 0, 1, 0, 1, 1, 1, 0), x = rnorm(12))
  cols <- c("score", "id", "Item", "x")
  ref <- dg(d, cols)
  expect_identical(dg(data.table::copy(d), cols), ref)
  ## Same shape, one score flipped.
  d2 <- data.table::copy(d); d2[3, score := 0]
  expect_false(identical(dg(d2, cols), ref))
  ## Same values, two rows swapped.
  d3 <- d[c(2, 1, 3:12)]
  expect_false(identical(dg(d3, cols), ref))
  ## A relabelled person.
  d4 <- data.table::copy(d); d4[id == "c", id := "z"]
  expect_false(identical(dg(d4, cols), ref))
  ## Columns the run does not use do not matter.
  d5 <- data.table::copy(d); d5[, unused := 1]
  expect_identical(dg(d5, cols), ref)
})

test_that("the build id names the installed code", {
  b <- bigIRT:::bigIRT_build_id()
  expect_identical(b[["version"]], as.character(utils::packageVersion("bigIRT")))
  expect_gt(length(b), 1L)
})
