## Normalisation must standardise a solution by its latent distribution, not by
## the spread of its ability point estimates.
##
## Point estimates are shrunk toward the prior mean: at ten responses per
## person their SD is about .75 on a metric whose latent SD is 1. Standardised
## by that spread, a fit's discriminations would flatten by about a quarter --
## on a metric the ability prior has already fixed -- while a simulated truth,
## standardised by its true abilities, is left alone, so curve recovery would
## favour whichever engine's slopes are steeper. normaliseIRT,
## compareIRTmodels' "normalized" form and fitIRT(normalise = TRUE) all use
## the latent distribution. Separately, normaliseIRT(robust = TRUE) sets a
## standard deviation, not the interquartile range, to normaliseScale.

test_that("normaliseIRT's robust scale is a standard deviation, not an interquartile range", {
  set.seed(1)
  th <- stats::rnorm(1e5) * 2 + 3
  out <- normaliseIRT(B = 0, Ability = th, A = 1, robust = TRUE)
  expect_lt(abs(stats::sd(out$Ability) - 1), .02)
  expect_lt(abs(stats::median(out$Ability)), .02)
  ## Whatever the scale, every person's linear predictor A * theta - B, and so
  ## every response probability, is unchanged.
  expect_equal(out$A * out$Ability - out$B, 1 * th - 0, tolerance = 1e-10)
})

skip_on_cran()
set.seed(3)
sim <- simIRT(Nsubs = 2000, Nitems = 40, Nscales = 1, NitemsAnswered = 10,
  AMean = 1, ASD = .2, BMean = 0, BSD = 1)
fit_args <- list(dat = sim$dat, pl = 2, cores = 1, marginalApprox = "laplace", ebayes = FALSE,
  verbose = 0, dropPerfectScores = FALSE)
f <- suppressWarnings(do.call(fitIRT, fit_args))

test_that("a fit's latent scale comes from its posterior, not its point estimates", {
  e <- extractMIRTpars(f)
  ## Asserted first, so the test cannot pass by the shrinkage not happening.
  expect_lt(stats::sd(e$Ability[, 1]), .85)
  expect_lt(abs(e$latent_sd - 1), .05)
})

test_that("normalising a fit already on the prior's metric leaves its loadings in place", {
  z <- compareIRTmodels(list(truth = sim, estimated = f))
  a_raw <- z$itempars[form == "raw" & source == "estimated" & parameter == "A", value]
  a_norm <- z$itempars[form == "normalized" & source == "estimated" & parameter == "A", value]
  expect_lt(abs(mean(a_norm) / mean(a_raw) - 1), .05)
  ## The normalized curve RMSE is then no worse than the raw one by more
  ## than the small scale correction; flattening the loadings would inflate
  ## it.
  c_raw <- mean(unique(z$itempars[form == "raw" & source == "estimated", .(item, itemCurveRMSE)])$itemCurveRMSE)
  c_norm <- mean(unique(z$itempars[form == "normalized" & source == "estimated", .(item, itemCurveRMSE)])$itemCurveRMSE)
  expect_lt(c_norm, c_raw * 1.15)

  fn <- suppressWarnings(do.call(fitIRT, c(fit_args, list(normalise = TRUE))))
  expect_lt(abs(mean(fn$pars$A) / mean(f$pars$A) - 1), .05)
})

test_that("a mirt fit is standardised by its estimated latent distribution", {
  skip_if_not_installed("mirt")
  w <- as.matrix(data.table::dcast(data.table::as.data.table(sim$dat), id ~ Item,
    value.var = "score")[, -1])
  m <- mirt::mirt(w, 1, itemtype = "2PL", verbose = FALSE)
  e <- extractMIRTpars(m, score_method = "MAP")
  expect_equal(unname(e$latent_sd), 1)
  expect_lt(stats::sd(e$Ability[, 1]), .9)
})

## normalise = TRUE is a reparameterisation: nothing a fit predicts or
## reports about measurement may change, and every part of the fit must move
## with the abilities: the person posterior (or reliability() changes), the
## covariate coefficients (or the abilities stop being base + xbar' beta),
## and the row-level parameters looIRT() reads. logLik() must not move with
## the rewritten abilityPrior's normalising constant.
test_that("normalise = TRUE changes nothing a fit predicts or reports about measurement", {
  ## The map is diagonal, one scale and shift per dimension, so it holds with
  ## an estimated correlation as well: the dimensions keep their meaning, a
  ## loading fixed at zero stays zero, and the correlation is unchanged.
  for(cfg in list(list(K = 1L, ecorr = FALSE), list(K = 2L, ecorr = FALSE), list(K = 2L, ecorr = TRUE))){
    K <- cfg$K
    set.seed(70 + K)
    R <- matrix(.6, K, K); diag(R) <- 1
    s <- simIRT(Nsubs = 600, Nitems = 15 * K, Nscales = K, NitemsAnswered = 15 * K,
      AMean = 1.5, ASD = .3, BMean = .5, BSD = 1, logitCMean = -20, logitCSD = 0,
      AbilityCorr = R)
    d <- data.table::as.data.table(s$dat)
    d[, x := stats::rnorm(1), by = id]
    d[, score := as.integer(stats::runif(.N) <
      stats::plogis(stats::qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6)) + .8 * x))]
    args <- list(dat = d, pl = 2, cores = 1, personPreds = "x", dropPerfectScores = FALSE,
      estimateAbilityCorr = cfg$ecorr,
      control = irtControl(keepCovariance = TRUE, refine = "none", certify = FALSE))
    f0 <- suppressWarnings(do.call(fitIRT, c(args, list(normalise = FALSE))))
    f1 <- suppressWarnings(do.call(fitIRT, c(args, list(normalise = list(mean = .3)))))
    lab <- paste0("K = ", K, if(cfg$ecorr) ", correlation estimated" else "")
    ## Asserted first, so the rest cannot pass by nothing having moved.
    expect_gt(max(abs(f1$pars$Ability - f0$pars$Ability)), .1, label = lab)
    expect_equal(reliability(f1)$empirical, reliability(f0)$empirical, tolerance = 1e-8, label = lab)
    expect_equal(f1$abilityPrior$corr, f0$abilityPrior$corr, tolerance = 1e-10, label = lab)
    expect_identical(as.matrix(f1$pars$A) == 0, as.matrix(f0$pars$A) == 0, label = lab)
    ## normaliseIRT() on the unnormalised fit gives the same parameters.
    n0 <- normaliseIRT(f0, normaliseMean = .3)
    expect_equal(unname(n0$A), unname(as.matrix(f1$pars$A)), tolerance = 1e-10, label = lab)
    expect_equal(unname(n0$B), unname(as.numeric(f1$pars$B)), tolerance = 1e-10, label = lab)
    expect_equal(unname(n0$Ability), unname(as.matrix(f1$pars$Ability)), tolerance = 1e-10, label = lab)
    expect_equal(as.numeric(logLik(f1)), as.numeric(logLik(f0)), tolerance = 1e-10, label = lab)
    ## Abilities are still base + xbar' beta, on the new metric.
    recon <- f1$personPosterior$mode + f1$pars$personPredsMean %*% t(f1$pars$Abilitybeta)
    expect_equal(unname(as.matrix(f1$pars$Ability)), unname(recon), tolerance = 1e-10, label = lab)
    ## Every row's linear predictor is unchanged, from the moved rows.
    eta1 <- rowSums(as.matrix(f1$pars$row_loadings) * as.matrix(f1$pars$row_ability)) - f1$pars$b_row
    expect_equal(eta1, f0$pars$eta_row, tolerance = 1e-8, label = lab)
    sd_cols <- if(K == 1L) "AbilitySD" else paste0("AbilitySD_", seq_len(K))
    expect_true(all(sd_cols %in% names(f1$personPars)), label = lab)
    expect_equal(f1$covariateEffects$AbilityStd, f0$covariateEffects$AbilityStd, tolerance = 1e-8,
      label = lab)
    if(requireNamespace("loo", quietly = TRUE))
      expect_equal(suppressWarnings(looIRT(f1, draws = 40L, seed = 9))$estimates,
        suppressWarnings(looIRT(f0, draws = 40L, seed = 9))$estimates, tolerance = 1e-8, label = lab)
  }
})

test_that("normalising a joint-MAP fit warns, because it does not recover the latent scale", {
  set.seed(11)
  sim <- simIRT(Nsubs = 3000, Nitems = 30, Nscales = 1, NitemsAnswered = 20,
    AMean = 1.2, ASD = .3, BMean = 0, BSD = 1, logitCMean = -20, logitCSD = 0)
  fit <- function(...) suppressWarnings(fitIRT(sim$dat, pl = 2, cores = 1, verbose = 0,
    dropPerfectScores = FALSE, ...))
  map <- fit(marginalApprox = "map")
  expect_warning(n <- normaliseIRT(map), "joint-MAP")
  expect_warning(fitIRT(sim$dat, pl = 2, cores = 1, verbose = 0, dropPerfectScores = FALSE,
    marginalApprox = "map", normalise = TRUE), "joint-MAP")
  expect_no_warning(normaliseIRT(fit()), message = "joint-MAP")
  ## What the warning is for: normalised, the loadings are still well above the
  ## generating ones. Normalising multiplies them by n$scale.
  m <- merge(sim$itemPars, map$itemPars, by = "Item", suffixes = c(".true", ".fit"))
  expect_gt(exp(mean(log(m$A.fit / m$A.true))) * n$scale[1], 1.15)
})
