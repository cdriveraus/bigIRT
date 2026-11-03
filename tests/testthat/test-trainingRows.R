skip_on_cran()
skip_if(.Machine$sizeof.pointer == 4, "32-bit")
library(data.table)

make_training_rows <- function(dat){
  dt <- copy(as.data.table(dat))[, row_id := .I]
  train_rows <- dt[, {
    n_train <- max(1L, min(.N - 1L, ceiling(.N / 2)))
    row_id[seq_len(n_train)]
  }, by = id]$V1
  missing_items <- setdiff(sort(unique(dt$Item)), sort(unique(dt[row_id %in% train_rows, Item])))
  if(length(missing_items)){
    extra_rows <- dt[Item %in% missing_items & !row_id %in% train_rows, .SD[1L], by = Item]$row_id
    train_rows <- sort(unique(c(train_rows, extra_rows)))
  }
  train_rows
}

test_that("trainingRows excludes held-out responses from fitIRT estimation", {
  set.seed(2601)
  sim <- simIRT(
    Nsubs = 120,
    Nitems = 24,
    Nscales = 1,
    NitemsAnswered = 12,
    AMean = 1.0,
    ASD = 0.12,
    BMean = 0,
    BSD = 0.8,
    logitCMean = -20,
    logitCSD = 0
  )

  training_rows <- make_training_rows(sim$dat)
  held_out_rows <- setdiff(seq_len(nrow(sim$dat)), training_rows)
  expect_true(length(training_rows) > 0L)
  expect_true(length(held_out_rows) > 0L)
  expect_true(all(sort(unique(sim$dat$id[training_rows])) == sort(unique(sim$dat$id))))
  expect_true(all(sort(unique(sim$dat$Item[training_rows])) == sort(unique(sim$dat$Item))))

  perturbed <- copy(sim$dat)
  perturbed[held_out_rows, score := 1L - score]

  fit_a <- fitIRT(
    sim$dat,
    pl = 2,
    cores = 1,
    priors = TRUE,
    ebayes = FALSE,
    marginalApprox = "laplace",
    trainingRows = training_rows,
    dropPerfectScores = FALSE,
    normalise = FALSE,
    verbose = 0
  )

  fit_b <- fitIRT(
    perturbed,
    pl = 2,
    cores = 1,
    priors = TRUE,
    ebayes = FALSE,
    marginalApprox = "laplace",
    trainingRows = training_rows,
    dropPerfectScores = FALSE,
    normalise = FALSE,
    verbose = 0
  )

  expect_length(fit_a$pars$pcorrect, nrow(sim$dat))
  expect_length(fit_b$pars$pcorrect, nrow(sim$dat))
  expect_true(all(is.finite(fit_a$pars$pcorrect)))
  expect_true(all(is.finite(fit_b$pars$pcorrect)))
  expect_equal_abs(fit_a$pars$A, fit_b$pars$A, tolerance = 1e-6)
  expect_equal_abs(fit_a$pars$B, fit_b$pars$B, tolerance = 1e-6)
  expect_equal_abs(fit_a$pars$Ability, fit_b$pars$Ability, tolerance = 1e-6)
  expect_equal_abs(fit_a$pars$pcorrect, fit_b$pars$pcorrect, tolerance = 1e-6)
})

## (From test-loo.R, which despite its name never called looIRT.) A held-out
## row's fitted probability and the training likelihood together give
## the full-data likelihood, to the tolerance 50 of 10,000 rows allow,
## single- and multi-threaded.
test_that("held-out rows add to the training likelihood", {
  skip_on_cran()
  set.seed(1)

  dat <- simIRT(Nsubs = 100,Nitems = 100,Nscales = 1,
    logitCMean = -20,logitCSD = .01,AMean = 1,ASD = .0,
    BMean=0,BSD = .5,
    AbilityMean = 0,AbilitySD = 1)

  wdat <- data.frame(dcast(data.table(dat$dat),formula = 'id ~ Item',value.var='score')[,-1])

  trainingSet <- (1:nrow(dat$dat))[sample(-1:-(nrow(dat$dat)),50)]

  fit <- fitIRT(dat$dat,cores=1,pl=1,verbose=0,priors=T,marginalApprox = "map",ebayes=TRUE)
  fit2 <- fitIRT(dat$dat,cores=1,pl=1,verbose=0,priors=T,trainingRows = trainingSet,marginalApprox = "map",ebayes=TRUE)

  # plot(fit$pars$p, fit2$pars$p)

  testthat::expect_equal(
    exp((sum(log(fit2$pars$p[-trainingSet]))-(-fit2$optim$logLik))/fit$prepared$Nobs),
    exp(fit$optim$logLik/fit$prepared$Nobs),
    tolerance = 1e-4, ignore_attr = TRUE)

  #parallel check
  fit <- fitIRT(dat$dat,cores=2,pl=1,verbose=0,priors=T,marginalApprox = "map",ebayes=TRUE)
  fit2 <- fitIRT(dat$dat,cores=2,pl=1,verbose=0,priors=T,trainingRows = trainingSet,marginalApprox = "map",ebayes=TRUE)

  testthat::expect_equal(
    exp((sum(log(fit2$pars$p[-trainingSet]))-(-fit2$optim$logLik))/fit$prepared$Nobs),
    exp(fit$optim$logLik/fit$prepared$Nobs),
    tolerance = 1e-4, ignore_attr = TRUE)

})
