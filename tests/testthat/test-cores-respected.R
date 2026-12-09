## `cores` is the number of threads the native kernels may use, in every
## function that takes it. Only fitIRT() and the score setup used to apply it;
## elsewhere the kernels ran on as many threads as RcppParallel had, every CPU
## by default, so modificationTests(cores = 1) used 4.8 CPU-seconds per
## second and its example under R CMD check broke CRAN's two-core limit.
##
## The session is set to three threads, and every package function that makes
## a native call records the thread setting it sees: under `cores = 1` each
## must see one. (helper-threads.R holds the suite at one thread, which is
## why nothing showed this before.)
skip_on_cran()

test_that("every function given cores = 1 runs its kernels on one thread", {
  set.seed(1)
  sim <- simIRT(Nsubs = 200, Nitems = 12, NitemsAnswered = 12, ASD = .2, BSD = 1,
    logitCMean = -20, logitCSD = 0)
  d <- as.data.frame(sim$dat)
  d$group <- d$id %% 2
  train <- which(d$id > 40)
  fit <- suppressWarnings(fitIRT(d, pl = 2, cores = 1, verbose = 0, trainingRows = train))

  old <- Sys.getenv("RCPP_PARALLEL_NUM_THREADS", unset = NA)
  on.exit(if(is.na(old)) Sys.unsetenv("RCPP_PARALLEL_NUM_THREADS") else
    RcppParallel::setThreadOptions(numThreads = as.integer(old)), add = TRUE)
  RcppParallel::setThreadOptions(numThreads = 3L)

  ns <- asNamespace("bigIRT")
  native <- Filter(function(n){
    f <- get(n, ns)
    is.function(f) && !is.primitive(f) && any(grepl(".Call(", deparse(body(f)), fixed = TRUE))
  }, ls(ns, all.names = TRUE))
  expect_gt(length(native), 5L)
  seen <- new.env()
  seen$threads <- character(0)
  for(n in native)
    suppressMessages(trace(n, where = ns, print = FALSE, tracer = bquote(
      assign("threads", c(get("threads", envir = .(seen)),
        Sys.getenv("RCPP_PARALLEL_NUM_THREADS", unset = "unset")), envir = .(seen)))))
  on.exit(for(n in native) suppressMessages(untrace(n, where = ns)), add = TRUE)

  calls <- list(
    checkConvergence = quote(checkConvergence(fit, cores = 1)),
    informationCriteria = quote(informationCriteria(fit, cores = 1)),
    itemInformation = quote(itemInformation(fit, method = "exact", cores = 1)),
    logLik = quote(logLik(fit, cores = 1)),
    vcov = quote(vcov(fit, cores = 1)),
    tidyIRT = quote(tidyIRT(fit, conf.int = TRUE, cores = 1)),
    heldoutPersonLogLik = quote(heldoutPersonLogLik(fit, cores = 1)),
    scoreContributions = quote(scoreContributions(fit, cores = 1)),
    scoreTest = quote(scoreTest(fit, covariates = unique(d[c("id", "group")]), cores = 1)),
    modificationTests = quote(modificationTests(fit, d, personCovariates = "group", cores = 1)),
    looIRT = if(requireNamespace("loo", quietly = TRUE))
      quote(looIRT(fit, draws = 20, seed = 1, cores = 1)))
  calls <- Filter(Negate(is.null), calls)
  for(nm in names(calls)){
    seen$threads <- character(0)
    suppressWarnings(eval(calls[[nm]]))
    expect_true(all(seen$threads == "1"), label = sprintf("%s: native calls at %s threads", nm,
      paste(unique(seen$threads), collapse = ", ")))
  }
  ## And the session's setting is back afterwards.
  expect_identical(Sys.getenv("RCPP_PARALLEL_NUM_THREADS"), "3")
})
