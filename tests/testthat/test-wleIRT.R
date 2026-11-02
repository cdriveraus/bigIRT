## wleIRT has to solve Warm's equation under the parameterisation the fit
## reports, p = c + (d - c) logistic(a theta - b). Until November 2026 it took
## logistic(a (theta - b)) and dropped d, and test-wleIRT-mirt.R could not see
## it: with loadings near one the two forms nearly agree, and a correlation
## with the truth above .5 survives either. These tests compare against the
## estimate formed independently from fit$itemPars.

wle_fixture <- function(){
  set.seed(1102)
  sim <- simIRT(Nsubs = 150, Nitems = 25, Nscales = 1, ASD = 0.5, BSD = 1.2,
    logitCMean = -20, logitCSD = 0)
  fitIRT(sim$dat, pl = 2, cores = 1, verbose = 0)
}

## The person's responses with their items' reported parameters.
wle_person <- function(fit, i){
  r <- which(fit$prepared$id == i)
  it <- fit$prepared$item[r]
  ip <- fit$itemPars
  list(y = fit$prepared$score[r], a = ip$A[it], b = ip$B[it], c = ip$C[it], d = ip$D[it])
}

test_that("wleIRT maximises the 2PL weighted likelihood in the fit's own parameterisation", {
  skip_on_cran()
  fit <- wle_fixture()
  ## The fixture has to be able to tell the two forms apart.
  expect_gt(sd(fit$itemPars$A), 0.2)
  expect_gt(sd(fit$itemPars$B), 0.5)
  out <- wleIRT(fit)

  ## For the 2PL the WLE maximises log L + log(I) / 2, a formulation that
  ## shares no code with the estimating equation wleIRT solves.
  pen <- function(theta, p){
    g <- stats::plogis(p$a * theta - p$b)
    sum(p$y * log(g) + (1 - p$y) * log(1 - g)) + 0.5 * log(sum(p$a^2 * g * (1 - g)))
  }
  ids <- which(is.finite(out$wle[, 1]))
  expect_gt(length(ids), 0.9 * fit$prepared$Nsubs)
  ref <- vapply(ids, function(i) optimize(pen, c(-8, 8), p = wle_person(fit, i),
    maximum = TRUE, tol = 1e-9)$maximum, numeric(1))
  expect_lt(max(abs(out$wle[ids, 1] - ref)), 2e-3)
})

test_that("wleIRT uses the lower and upper asymptotes", {
  skip_on_cran()
  fit <- wle_fixture()
  ## Give every item asymptotes, in both places the fit reports them.
  fit$itemPars$C <- 0.15; fit$itemPars$D <- 0.9
  fit$pars$C[] <- 0.15; fit$pars$D[] <- 0.9
  if(!is.null(fit$rowEffective)){
    fit$rowEffective$c[] <- 0.15; fit$rowEffective$d[] <- 0.9
  }
  out <- wleIRT(fit)

  ## Warm's equation for the 4PL, written out directly.
  warm <- function(theta, p){
    g <- stats::plogis(p$a * theta - p$b)
    P <- p$c + (p$d - p$c) * g
    dP <- (p$d - p$c) * p$a * g * (1 - g)
    d2P <- dP * p$a * (1 - 2 * g)
    sum((p$y - P) * dP / (P * (1 - P))) +
      sum(dP * d2P / (P * (1 - P))) / (2 * sum(dP^2 / (P * (1 - P))))
  }
  ids <- which(is.finite(out$wle[, 1]))
  expect_gt(length(ids), 0.8 * fit$prepared$Nsubs)
  ref <- vapply(ids, function(i){
    p <- wle_person(fit, i)
    tryCatch(uniroot(warm, c(-8, 8), p = p, tol = 1e-10)$root, error = function(e) NA_real_)
  }, numeric(1))
  ok <- is.finite(ref)
  expect_gt(mean(ok), 0.9)
  expect_lt(max(abs(out$wle[ids[ok], 1] - ref[ok])), 2e-3)
})
