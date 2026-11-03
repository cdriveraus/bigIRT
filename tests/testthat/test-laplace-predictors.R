skip_on_cran()
skip_if(.Machine$sizeof.pointer == 4, "32-bit")

## Covariate effects at K > 1 come back as K x P matrices. (Two tests that
## compared Laplace covariate effects with joint MAP's, unlinked, sat behind
## an environment variable nothing set; they are gone. MAP's latent scale is
## set by its priors, so its parameters are not comparable without linking:
## the comparison could neither pass nor fail for the right reason.)
test_that("laplace reports multivariate predictor effects with matrix dimensions", {
  set.seed(13)

  Np <- 500
  Ni <- 45
  K <- 2
  itempreds <- matrix(rnorm(Ni * 2, sd = 0.25), Ni, 2)
  personpreds <- matrix(rnorm(Np * 2, sd = 0.25), Np, 2)
  colnames(itempreds) <- c("I1", "I2")
  colnames(personpreds) <- c("P1", "P2")
  loadings <- matrix(0, nrow = Ni, ncol = K)
  loadings[seq_len(Ni / 2), 1] <- 1
  loadings[(Ni / 2 + 1):Ni, 2] <- 1

  sim <- simIRT(
    Nsubs = Np,
    Nitems = Ni,
    Nscales = K,
    mirt = TRUE,
    loadings = loadings,
    AbilityCorr = matrix(c(1, 0.35, 0.35, 1), 2, 2),
    itemPreds = itempreds,
    personPreds = personpreds,
    AitemPredEffects = c(0.15, -0.08),
    BitemPredEffects = c(0.20, -0.10),
    AbilityPredEffects = matrix(c(0.30, -0.18, -0.12, 0.22), 2, 2, byrow = TRUE),
    logitCMean = -20,
    logitCSD = 0
  )

  fit <- fitIRT(sim$dat, pl = 2, marginalApprox = "laplace", priors = irtPriors(betaSD = 25),
    ebayes = FALSE, estimateAbilityCorr = TRUE, cores = 1, loadings = loadings,
    AitemPreds = c("I1", "I2"), BitemPreds = c("I1", "I2"), personPreds = c("P1", "P2"),
    dropPerfectScores = FALSE, normalise = FALSE, verbose = 0,
    control = irtControl(maxIter = 60))

  expect_equal(dim(fit$pars$Abilitybeta), c(K, 2))
  expect_equal(dim(fit$covariateEffects$Ability), c(K, 2))
  expect_true(all(is.finite(fit$covariateEffects$Ability)))
  expect_true(all(is.finite(fit$covariateEffects$A)))
  expect_true(all(is.finite(fit$covariateEffects$B)))
})
