# bigIRT 0.3.0

First CRAN release.

bigIRT fits binary item response models, 1PL to 4PL, to large and sparse
data in long format, by marginal maximum likelihood or by the joint
posterior mode. The marginal likelihood uses a Laplace approximation,
refined by adaptive quadrature or a second-order Laplace approximation where
the first-order one is not accurate enough. Score tests for DIF
and ability covariates (`scoreTest()`), model building judged on held-out
persons (`improveModel()`), and the usual tools for information,
reliability, item fit and held-out prediction work on any fit.

## For users of the GitHub versions

Old calls give an error rather than being translated. The changes most
likely to affect existing code:

* `fitIRT()`'s tuning and prior arguments moved into
  `control = irtControl()` and `priors = irtPriors()`, and `normaliseScale`
  and `normaliseMean` into `normalise = list(scale = , mean = )`. A call
  with an old name stops and says where it went. Any other unknown argument
  is an error too.
* There are no `options(bigIRT.*)`. The ones that changed a fit are
  `irtControl()` settings, and a session that still sets one gets an error
  saying where it went.
* `marginalApprox` takes `"laplace"` or `"map"`; the aliases `"none"`,
  `"laplace_fast"` and `"laplace_direct"` are gone.
* Renamed: `heldoutLogLik()` is `heldoutPersonLogLik()`, `heldoutMetrics()`
  is `heldoutResponseMetrics()`, and `IRTic()` is `informationCriteria()`.
* No longer exported: `plotLaplaceDiagnostics()` (use
  `plot(fit, "convergence")`), `checkMirtBridge()` (`as.mirt()` now checks
  its result itself), `normaliseMIRT()` (`normaliseIRT()` takes any number
  of dimensions), `glanceIRT()` and `augmentIRT()` (use `broom::glance()`
  and `broom::augment()`), `dropPerfectScores()` (use
  `fitIRT(dropPerfectScores = TRUE)`), `personCovarianceMatrices()`,
  `personCovarianceMatrices_R()`, `rowLoadingsToSparse()`, and the
  simulation-study tools `IRTcurve()`, `extractMIRTpars()` and
  `compareIRTmodels()`.
* `dropPerfectScores` is `FALSE` by default. Dropping persons with all
  responses correct biases the upper asymptotes and the tests for them.
* `personPars` has columns `Ability` and `AbilitySD` in one dimension, and
  `Ability_<label>` and `AbilitySD_<label>` in several, as `itemPars` names
  loadings.
* `items` arguments take item labels, as in the data. `scale` names a
  dimension by its label, and `scale_index` is gone.
* `vcov(fit)` is a sparse block-diagonal matrix, not an array.
* `cores` defaults to six, or to the number of CPUs available if that is
  fewer, and limits the threads of every function that takes it.

## Fixes that change results

Fits and scores made with 0.2.0 can differ:

* The Laplace gradient was approximate for persons whose curvature was
  clipped on some dimensions but not others, which is common in 3PL data,
  so such fits could stop short of the optimum. `logLik()` was off by about
  6 nats per fixed ability.
* A multidimensional fit with an estimated correlation could run a
  correlation to exactly 1 and stop 150 nats or more short of the optimum
  while reporting convergence.
* With `keepInternals = TRUE` and an estimated correlation, score tests and
  `heldoutPersonLogLik()` used the uncorrelated starting prior.
* `wleIRT()` treated `B` as a difficulty rather than an intercept and
  ignored the upper asymptote, so its estimates were wrong for every item
  with a loading other than 1.
* Empirical Bayes used the held-out rows in its prior updates, so a fit with
  `trainingRows` differed from a fit to the training rows alone.
* `covariateEffects$AbilityStd` divided by the SD of the shrunk ability
  estimates rather than the latent SD.
* `testInformation(scale = )` was ignored, and `simIRT()`'s `personPars`
  was wrong with more than one dimension.

The full development history is in `dev/NEWS-history.md` in the GitHub
repository, <https://github.com/cdriveraus/bigIRT>.
