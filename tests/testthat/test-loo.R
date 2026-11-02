skip_on_cran()
skip_if(.Machine$sizeof.pointer == 4, "32-bit")
cores=2


test_that("looSimple", {
  set.seed(1)

  require(data.table)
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
