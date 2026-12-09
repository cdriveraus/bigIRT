## Every fit keeps each person's posterior precision, and that is all that
## reliability(), looIRT(), vcov(fit, "person") and the optimiser trace's
## posterior spread need. They used to read only the covariances, which a fit
## keeps only under irtControl(keepCovariance = TRUE): reliability() stopped,
## summary() (which catches the error) left reliability out of a default fit
## without saying so, and plot(fit, "convergence") drew an empty
## posterior-spread panel.
skip_on_cran()

fit_pair <- function(K, diagnostics = FALSE){
  set.seed(80 + K)
  s <- simIRT(Nsubs = 400, Nitems = 15, Nscales = K, NitemsAnswered = 15,
    AMean = 1.2, ASD = .2, logitCMean = -20, logitCSD = 0)
  ## An estimated correlation keeps the covariances whatever is asked.
  fit <- function(keep) suppressWarnings(fitIRT(s$dat, pl = 2, cores = 1, verbose = 0,
    dropPerfectScores = FALSE, estimateAbilityCorr = FALSE, control = irtControl(keepCovariance = keep, refine = "none",
      certify = FALSE, diagnostics = diagnostics)))
  list(kept = fit(TRUE), default = fit(FALSE))
}

test_that("reliability comes from the posterior precision when no covariance was kept", {
  for(K in 1:2){
    f <- fit_pair(K)$kept
    expect_false(is.null(f$personPosterior$covariance))
    g <- f; g$personPosterior$covariance <- NULL
    expect_equal(reliability(g), reliability(f), tolerance = 1e-8, label = paste("K =", K))
    expect_false(is.null(summary(g)$reliability), label = paste("K =", K))
  }
})

test_that("vcov(fit, 'person') and looIRT invert the precision when no covariance was kept", {
  skip_if_not_installed("loo")
  for(K in 1:2){
    f <- fit_pair(K)$kept
    g <- f; g$personPosterior$covariance <- NULL
    expect_equal(vcov(g, "person"), f$personPosterior$covariance, tolerance = 1e-8,
      label = paste("K =", K))
    l0 <- suppressWarnings(looIRT(g, draws = 50, seed = 3))
    l1 <- suppressWarnings(looIRT(f, draws = 50, seed = 3))
    expect_equal(l0$estimates, l1$estimates, tolerance = 1e-6, label = paste("K =", K))
  }
})

test_that("the optimiser trace reports posterior spread without kept covariances", {
  for(K in 1:2){
    p <- fit_pair(K, diagnostics = TRUE)
    expect_null(p$default$personPosterior$covariance)
    d0 <- p$default$laplaceDiagnostics; d1 <- p$kept$laplaceDiagnostics
    expect_true(all(is.finite(d0$meanPosteriorSD)), label = paste("K =", K))
    expect_equal(d0$meanPosteriorSD, d1$meanPosteriorSD, tolerance = 1e-8, label = paste("K =", K))
    expect_equal(d0$maxPosteriorSD, d1$maxPosteriorSD, tolerance = 1e-8, label = paste("K =", K))
  }
})
