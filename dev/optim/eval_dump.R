# One direct-Laplace evaluation at a cached fit, dumped for comparison across
# builds: value, full gradient, person modes, precision and its Cholesky factor.
#   Rscript eval_dump.R <lib> <fit.rds> <out.rds> [threads]
args <- commandArgs(TRUE)
.libPaths(c(args[1], .libPaths()))
suppressPackageStartupMessages(library(bigIRT))
ns <- asNamespace("bigIRT")
fit <- readRDS(args[2])
th <- if(length(args) >= 4) as.integer(args[4]) else 4L
RcppParallel::setThreadOptions(numThreads = th)
## Start the person modes away from the fitted ones, so the Newton loop takes
## several iterations and its line searches are exercised, not just one step.
d <- ns$bigIRT_direct_eval_from_fit(fit, keep_covariance = TRUE, cores = th)
ctx <- d$context
tb <- fit$internals$thetaBase
set.seed(1); tb0 <- tb + matrix(rnorm(length(tb), 0, 0.7), nrow(tb))
ev <- ns$bigIRT_laplace_direct_objective(par = d$par, state = fit$internals$state,
  sdat = d$sdat, prior_precision = fit$internals$priorPrecision, theta_init = tb0,
  jitter = 1e-6, keep_covariance = TRUE, context = ctx)
saveRDS(list(value = ev$value, grad = ev$approx_grad, theta = ev$posterior$theta_mode,
  prec = ev$posterior$precision, chol = ev$posterior$precision_chol,
  cov = ev$posterior$covariance, niter = ev$posterior$niter,
  status = ev$posterior$status_code), args[3])
