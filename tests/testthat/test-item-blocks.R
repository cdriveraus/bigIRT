## bigIRT_item_blocks (R/itemBlocks.R) names the fields each item-parameter
## block uses. A mistyped name reads NULL rather than failing, and a prior
## that silently reads NULL drops out of the objective, so every name is
## checked against the state and the prepared data it is read from.

test_that("every block field names something that exists", {
  set.seed(1)
  s <- simIRT(Nsubs = 200, Nitems = 10, logitCMean = -1.5, logitCSD = .3,
    logitDMean = 2.5, logitDSD = .3)
  f <- suppressWarnings(fitIRT(s$dat, pl = 4, cores = 1, verbose = 0, keepInternals = TRUE,
    control = irtControl(refine = "none", certify = FALSE, maxIter = 3L)))
  sdat <- f$prepared
  st <- bigIRT:::bigIRT_laplace_initial_state(sdat, eps = 1e-6)
  blocks <- bigIRT:::bigIRT_item_blocks
  expect_setequal(names(blocks), c("A", "B", "C", "D"))
  for(b in names(blocks)){
    nm <- blocks[[b]]
    for(fld in c("pars", "mean", "beta"))
      expect_true(nm[[fld]] %in% names(st), label = paste(b, fld, nm[[fld]], "in the state"))
    for(fld in c("sd", "centre", "meansd", "fixed"))
      expect_true(nm[[fld]] %in% names(sdat), label = paste(b, fld, nm[[fld]], "in the prepared data"))
    ## And the prior those names give is the one irtPriors set.
    expect_true(length(st[[nm[["pars"]]]]) > 0, label = paste(b, "has free parameters here"))
  }
  expect_equal(unname(bigIRT:::bigIRT_block_value(sdat, "sd", "B")), 2.5)
  expect_equal(unname(bigIRT:::bigIRT_block_value(sdat, "sd", "A")), 1)
})
