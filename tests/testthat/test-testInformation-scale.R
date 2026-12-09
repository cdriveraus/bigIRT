## testInformation(scale =) selects a dimension of the loadings. itemPars has
## no Scale column, so matching against one would silently ignore the
## argument and sum every item's information about its own dimension on one
## axis.

test_that("testInformation is about the dimension asked for", {
  skip_on_cran()
  set.seed(1102)
  s <- simIRT(Nsubs = 600, Nitems = 20, Nscales = 2, NitemsAnswered = 10,
    ASD = .3, BSD = 1, logitCMean = -20, logitCSD = 0)
  f <- fitIRT(s$dat, pl = 2, cores = 1, verbose = 0, control = irtControl(refine = "none"))
  A <- f$pars$A
  expect_equal(ncol(A), 2L)

  expect_error(testInformation(f), "dimensions")
  expect_error(testInformation(f, scale = 3), "dimension labels")

  th <- seq(-3, 3, .5)
  for(k in 1:2){
    ti <- testInformation(f, theta = th, scale = k)
    on <- which(A[, k] != 0)
    expect_equal(ti$n_items, length(on))
    ## The 2PL information along dimension k, written out from the fit.
    g <- plogis(outer(th, A[on, k]) - matrix(f$itemPars$B[on], length(th), length(on), byrow = TRUE))
    ref <- rowSums(sweep(g * (1 - g), 2, A[on, k]^2, `*`))
    expect_equal(ti$test_information, ref, tolerance = 1e-6)
    ## The labels here are 1 and 2: as numbers or as text.
    expect_equal(testInformation(f, theta = th, scale = colnames(A)[k])$test_information,
      ti$test_information)
  }
  expect_false(isTRUE(all.equal(testInformation(f, theta = th, scale = 1)$test_information,
    testInformation(f, theta = th, scale = 2)$test_information)))
})
