## The thread count (R/utils.R). fitIRT() restores the session's thread
## setting when it finishes, or every later parallel computation in the
## session would run at the fit's count; and `cores` is capped at the
## threads the process may use (on Linux a CPU reservation sets its affinity
## mask).

test_that("cores defaults to six or fewer and never exceeds what is available", {
  avail <- bigIRT_available_cores()
  expect_gte(avail, 1L)
  expect_equal(bigIRT_cores(NULL), min(6L, avail))
  expect_equal(bigIRT_cores(1L), 1L)
  expect_equal(bigIRT_cores(1e5), avail)
  expect_error(bigIRT_cores(0), "positive")
})

test_that("a fit puts the session's thread setting back", {
  set.seed(4)
  s <- simIRT(Nsubs = 60, Nitems = 6)
  fit <- function(cores) suppressWarnings(fitIRT(s$dat, pl = 1, cores = cores, verbose = 0,
    control = irtControl(refine = "none", certify = FALSE, maxIter = 2L)))
  old <- Sys.getenv("RCPP_PARALLEL_NUM_THREADS", unset = NA)
  on.exit(if(is.na(old)) Sys.unsetenv("RCPP_PARALLEL_NUM_THREADS") else
    RcppParallel::setThreadOptions(numThreads = as.integer(old)), add = TRUE)
  RcppParallel::setThreadOptions(numThreads = 3L)
  fit(1L)
  expect_identical(Sys.getenv("RCPP_PARALLEL_NUM_THREADS"), "3")
  ## Unset before, unset after.
  Sys.unsetenv("RCPP_PARALLEL_NUM_THREADS")
  fit(1L)
  expect_true(is.na(Sys.getenv("RCPP_PARALLEL_NUM_THREADS", unset = NA)))
})
