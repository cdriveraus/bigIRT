## The kernels group responses by person through an index (bigirt_obsindex.h).
## They used to rebuild it on every call -- two serial passes over every
## response, twice per evaluation, a third of an evaluation at 16 threads --
## and now borrow the row context's (person_row_order, person_row_start). The
## borrowed index must give exactly what the built one gives, and one that
## does not belong to the responses must be refused, not used.

index_fixture <- function(){
  set.seed(31)
  s <- simIRT(Nsubs = 150, Nitems = 12, logitCMean = -1.5, logitCSD = .3)
  ## (Shuffled, though the prepared data are sorted by person whatever the
  ## input order, so the index is the identity on a fit's own rows.)
  d <- data.table::as.data.table(s$dat)[sample(nrow(s$dat))]
  f <- suppressWarnings(fitIRT(d, pl = 3, cores = 1, verbose = 0, keepInternals = TRUE,
    control = irtControl(refine = "none", certify = FALSE, maxIter = 3L)))
  sdat <- f$internals$sdat
  st <- bigIRT_laplace_initial_state(sdat, eps = 1e-6, corr_paramization = "cpc")
  built <- bigIRT_laplace_context(sdat, st)
  list(sdat = sdat, built = built,
    par = bigIRT_laplace_pack_direct_state(built$state, sdat, layout = built$layout),
    pp = bigIRT_laplace_prior_mats(sdat, jitter = 1e-6)$precision_array)
}

eval_with <- function(x, rc){
  ctx <- x$built$context; ctx$row_context <- rc
  bigIRT_laplace_direct_objective(par = x$par, state = x$built$state, sdat = x$sdat,
    prior_precision = x$pp, theta_init = x$built$state$AbilityBase, context = ctx)
}

test_that("a borrowed person index gives exactly the built one's evaluation", {
  x <- index_fixture()
  ## One thread: with several, the reduction's order (and so the last bit of
  ## the gradient) varies from call to call whatever the index.
  bigIRT_local_threads(1L)
  rc <- x$built$context$row_context
  expect_gt(length(rc$person_row_order), 0L)
  borrowed <- eval_with(x, rc)
  rc0 <- rc; rc0$person_row_order <- NULL; rc0$person_row_start <- NULL
  own <- eval_with(x, rc0)
  expect_identical(borrowed$value, own$value)
  expect_identical(borrowed$approx_grad, own$approx_grad)
  expect_identical(borrowed$posterior$theta_mode, own$posterior$theta_mode)
})

test_that("an index that does not belong to the responses is refused", {
  x <- index_fixture()
  rc <- x$built$context$row_context
  ## Another person's rows first: caught by the first-row check.
  bad <- rc; o <- bad$person_row_order; s <- bad$person_row_start
  first <- s[-length(s)] + 1L
  bad$person_row_order[first[1:2]] <- o[first[2:1]]
  expect_error(eval_with(x, bad), "does not match")
  ## Offsets that do not end at the number of responses.
  bad2 <- rc; bad2$person_row_start[length(bad2$person_row_start)] <- 0L
  expect_error(eval_with(x, bad2), "does not match")
  ## Built for a subset of the rows.
  bad3 <- rc; bad3$person_row_order <- bad3$person_row_order[-1L]
  expect_error(eval_with(x, bad3), "does not match")
})
