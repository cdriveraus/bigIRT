#' The 'bigIRT' package
#'
#' @description
#' Fits binary item response theory (IRT) models to large, sparse response
#' data in long format. [fitIRT()] estimates 1PL to 4PL models, in one or more
#' dimensions and with covariates on ability and on the item parameters, by
#' marginal maximum likelihood or by the joint posterior mode. Its help page
#' lists the functions that work on a fit. [simIRT()] generates data in the
#' format [fitIRT()] expects.
#'
#' @name bigIRT-package
#' @aliases bigIRT
#' @useDynLib bigIRT, .registration = TRUE
#' @import methods
#' @import data.table mize
#' @importFrom Rcpp evalCpp
#' @importFrom RcppParallel RcppParallelLibs
#' @importFrom stats median quantile var rnorm qnorm
#' @importFrom stats nobs logLik vcov
#' @importFrom stats AIC BIC cor cov2cor dnorm rbinom runif sd setNames
#' @importFrom graphics abline matplot
#' @importFrom utils head tail write.csv
#' @importFrom graphics par hist arrows points axis mtext legend
#' @keywords internal
#' @examples
#' sim <- simIRT(Nsubs = 300, Nitems = 20, ASD = .2, logitCMean = -20, logitCSD = 0)
#' fit <- fitIRT(sim$dat, pl = 2, cores = 1)
#' fit
"_PACKAGE"
