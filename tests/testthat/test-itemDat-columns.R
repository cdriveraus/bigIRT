## itemDat used to assign B and C together, so a 2PL itemDat with no C column
## failed with "column C not found". Only the columns given should be fixed.

test_that("a 2PL itemDat may fix A and B without a C column", {
  skip_on_cran()
  set.seed(1102)
  sim <- simIRT(Nsubs = 200, Nitems = 15, Nscales = 1, ASD = .3, BSD = 1,
    logitCMean = -20, logitCSD = 0)
  fixed <- data.frame(Item = c("2", "5", "9"), A = c(.7, 1.3, 1), B = c(-.5, .4, 1.1))
  fit <- fitIRT(sim$dat, pl = 2, cores = 1, verbose = 0, itemDat = fixed)
  ip <- fit$itemPars[match(fixed$Item, fit$itemPars$Item), ]
  expect_equal(ip$A, fixed$A, tolerance = 1e-12)
  expect_equal(ip$B, fixed$B, tolerance = 1e-12)
  ## The rest are estimated.
  free <- fit$itemPars[!fit$itemPars$Item %in% fixed$Item, ]
  expect_gt(sd(free$B), .3)
})

test_that("itemDat with only B fixes B and leaves A free", {
  skip_on_cran()
  set.seed(1103)
  sim <- simIRT(Nsubs = 200, Nitems = 15, Nscales = 1, ASD = .3, BSD = 1,
    logitCMean = -20, logitCSD = 0)
  fixed <- data.frame(Item = c("3", "7"), B = c(.25, -.75))
  fit <- fitIRT(sim$dat, pl = 2, cores = 1, verbose = 0, itemDat = fixed)
  ip <- fit$itemPars[match(fixed$Item, fit$itemPars$Item), ]
  expect_equal(ip$B, fixed$B, tolerance = 1e-12)
  expect_false(isTRUE(all.equal(ip$A, c(1, 1))))
})

test_that("the closing warning names the failure that happened", {
  msg <- bigIRT:::bigIRT_fit_stop_message
  expect_null(msg(list(converged = TRUE), "Laplace"))
  expect_equal(msg(list(numerical_failure = TRUE, person_mode_failures = 0L), "Laplace"),
    "Laplace stopped with a non-finite objective or gradient.")
  expect_equal(msg(list(numerical_failure = TRUE, person_mode_failures = 2L), "Laplace"),
    "Laplace stopped with a non-finite objective or gradient, and 2 unresolved person modes.")
  expect_equal(msg(list(person_mode_failures = 3L), "Laplace"),
    "Laplace stopped with person-mode failures (3 unresolved).")
  expect_equal(msg(list(iteration_limit = TRUE), "Laplace"),
    "Laplace stopped with the iteration limit.")
})
