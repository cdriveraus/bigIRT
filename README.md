
# bigIRT

<!-- badges: start -->

[![R-CMD-check](https://github.com/cdriveraus/bigIRT/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/cdriveraus/bigIRT/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

Item response theory for large, sparse response sets in long format.
bigIRT fits binary 1PL to 4PL models by marginal maximum likelihood,
using a Laplace approximation for the integral over person abilities. It
works one response row at a time and never builds the wide
person-by-item matrix, so millions of responses and hundreds of
thousands of people are an ordinary input.

What is implemented:

|  |  |
|----|----|
| **Models** | 1PL, 2PL, 3PL, 4PL |
| **Estimation** | Marginal ML with a Laplace approximation (`marginalApprox = "laplace"`, the default), or the joint posterior mode (`"map"`), with the same arguments and output |
| **Person covariates** | On ability, varying between *or within* a person |
| **Item covariates** | On any of the four item parameters, shared or item-specific |
| **Multiple dimensions** | Several scales at once, confirmatory loading patterns, estimated latent correlation |
| **Priors** | Fixed, or hyperparameters estimated from the data (`ebayes`) |
| **Validation** | Response-level or whole-person holdout, PSIS-LOO, AIC/BIC |
| **Diagnostics** | Item and test information, standard errors, empirical ICCs, infit/outfit, reliability, convergence by parameter block |
| **Interop** | `mirt` in both directions, `broom` tidiers, HTML report |

## Install

On Windows, first install Rtools:
<https://cran.r-project.org/bin/windows/Rtools/>

``` r
remotes::install_github('cdriveraus/bigIRT',
  INSTALL_opts = "--no-multiarch",
  dependencies = c("Depends", "Imports"))
```

## The data

One row per response. You need a person column, an item column, a scale
column, and a binary score; anything else in the data can be used as a
covariate. `simIRT()` generates data in exactly this shape:

``` r
library(bigIRT)
library(data.table)

set.seed(1)
sim <- simIRT(Nsubs = 2000, Nitems = 120, Nscales = 1, NitemsAnswered = 30,
  AMean = 1, ASD = .4, BMean = 0, BSD = 1,
  logitCMean = -20, logitCSD = 0, logitDMean = 20, logitDSD = 0)

dat <- data.table(sim$dat)
head(dat[, .(id, Item, Scale, score)])
#>       id  Item Scale score
#>    <int> <int> <int> <int>
#> 1:     1    46     1     1
#> 2:     1   106     1     1
#> 3:     1    20     1     1
#> 4:     1   119     1     0
#> 5:     1    68     1     0
#> 6:     1    38     1     1
```

2,000 people answered 30 of 120 items each: 60,000 rows out of a
possible 240,000. Column names are arguments, so your own names are fine
(`fitIRT(dat, id = "student", item = "code", score = "correct")`).

## Fitting

``` r
set.seed(2)
train <- sample(nrow(dat), 0.9 * nrow(dat))   # hold a tenth back

tm <- system.time(
  fit <- fitIRT(dat, pl = 2,
    marginalApprox = "laplace",   # the default
    trainingRows = train,
    keepInternals = TRUE,         # keep what standard errors need
    control = irtControl(diagnostics = TRUE),  # keep the optimiser trace
    cores = 2, dropPerfectScores = FALSE, normalise = FALSE,
    verbose = 0)
)

fit
#> bigIRT fit: Laplace | 2000 persons, 120 items, 1 dimensions
#> Objective: -29585.629815
#> Optimiser: strictly converged after 15 iteration(s) [certified]
#> Certificate: certified -- 7.1e-06 nats of predicted gain left, under 0.001 (fast curvature, 2 evaluations)
```

That is 1.2 seconds for 60,000 responses on two cores. **Always check
the status line.** `strictly converged` is what you want; anything else
means read `fit$laplaceStatus` and `checkConvergence()` before using the
numbers.

`summary()` gives the item parameters, their standard errors, the
effective parameter count, reliability and the held-out prediction
together:

``` r
summary(fit)
#> bigIRT summary (Laplace)
#> 2000 persons, 120 items, 60000 responses, 1 dimension(s)
#> Termination: certified
#> AIC (effective df): 62560.4
#> 
#> Item parameters:
#>        A                B                 C           D    
#>  Min.   :0.1333   Min.   :-2.5300   Min.   :0   Min.   :1  
#>  1st Qu.:0.7214   1st Qu.:-0.5528   1st Qu.:0   1st Qu.:1  
#>  Median :0.9523   Median :-0.1151   Median :0   Median :1  
#>  Mean   :0.9843   Mean   : 0.0383   Mean   :0   Mean   :1  
#>  3rd Qu.:1.2014   3rd Qu.: 0.6734   3rd Qu.:0   3rd Qu.:1  
#>  Max.   :2.0571   Max.   : 4.3937   Max.   :0   Max.   :1  
#> Median standard error: B 0.113  A 0.239  (the certificate's curvature; see ?itemInformation)
#> Effective item parameters: 231.3
#> 
#> Abilities:
#>        1            
#>  Min.   :-2.344389  
#>  1st Qu.:-0.639088  
#>  Median :-0.000735  
#>  Mean   : 0.001506  
#>  3rd Qu.: 0.601571  
#>  Max.   : 2.484769  
#> 
#> Reliability:
#>  scale mean_error_variance observed_variance empirical marginal  mean_sem
#>      1            0.170349         0.7984696 0.8241683 0.829651 0.4127336
#> 
#> Held out (6000 responses): log loss 0.5610, Brier 0.1920 (base rate 0.2197), AUC 0.776
```

Against the parameters `simIRT()` generated. The simulation and the fit
both have standard normal abilities, so they are on the same metric
already and compare directly. `sim$itemPars` and `sim$personPars` have
the shape and convention of the fit’s own tables (`B` an intercept, as
`fitIRT()` reports it), so the comparison is a join:

``` r
items   <- merge(sim$itemPars, fit$itemPars, by = "Item", suffixes = c(".true", ".fit"))
persons <- merge(sim$personPars, fit$personPars, by = "id", suffixes = c(".true", ".fit"))

local({
  op <- par(mfrow = c(1, 3), mar = c(4.2, 4.2, 2.2, 1)); on.exit(par(op))
  panels <- list(A = items[, c("A.true", "A.fit")], B = items[, c("B.true", "B.fit")],
    Ability = persons[, c("Ability.true", "Ability.fit")])
  for(p in names(panels)){
    x <- panels[[p]][[1]]; y <- panels[[p]][[2]]
    plot(x, y, pch = 16, cex = .5, col = "#00000055",
      xlab = "generating value", ylab = "estimate",
      main = sprintf("%s   (r = %.3f)", p, cor(x, y)))
    abline(0, 1, col = "red")
  }
})
```

<img src="man/figures/README-recovery-1.png" alt="Three scatterplots of estimate against generating value, each with a red identity line. Loadings (A, r = 0.95) and intercepts (B, r = 0.99) lie along the line. Abilities (r = 0.90) form a broader cloud that is flatter than the line at both ends, as shrunk estimates should be."  />

The ability estimates are posterior modes, shrunk toward the prior mean,
so they scatter about a line flatter than the identity.

### What comes back

|  |  |
|----|----|
| `fit$itemPars` | One row per item: `Item`, `A`, `B`, `C`, `D` |
| `fit$personPars` | One row per person: `id`, `Ability` and its posterior SD `AbilitySD` (`Ability_<scale>` and `AbilitySD_<scale>` with several scales) |
| `fit$pars$Ability` | Ability point estimates, persons x scales |
| `fit$covariateEffects` | Covariate effects, raw (`$Ability`) and standardised (`$AbilityStd`) |
| `fit$pars$Abilitybeta` | Person-covariate coefficients, as estimated |
| `fit$pars$Bbeta`, `$Abeta`, `$Cbeta`, `$Dbeta` | Item-covariate coefficients |
| `fit$pars$pcorrect` | Per-response probability of a correct answer, in *your* row order |
| `fit$pars$p` | Per-response probability of the response actually observed |
| `fit$abilityPrior$corr` | Latent correlation between scales |
| `fit$personPosterior` | Person modes, precisions, covariances, per-person convergence |
| `fit$laplaceStatus` | Convergence status, iterations, stop reason |
| `fit$optim$logLik` | Optimiser objective. For a likelihood use `logLik(fit)` |

`fit$pars$pcorrect` and `fit$pars$p` are mapped back to the row order of
the data you passed in, so they index with the same row numbers you used
for `trainingRows`. Scoring the held-out rows by hand reproduces what
`heldoutResponseMetrics()` reports, which is the check that the mapping
is right:

``` r
heldout <- setdiff(seq_len(nrow(dat)), train)
brier <- mean((dat$score[heldout] - fit$pars$pcorrect[heldout])^2)

c(by_hand = brier, heldoutResponseMetrics = heldoutResponseMetrics(fit)$brier)
#>                by_hand heldoutResponseMetrics 
#>              0.1920232              0.1920232
```

Other row-level output (`b_row`, `eta_row`, `row_ability`,
`fit$prepared`) stays in the internal person-sorted order.
`fit$pars$originalRow` maps between the two.

### Arguments worth knowing

|  |  |
|----|----|
| `pl` | 1 to 4. Number of item parameters |
| `marginalApprox` | `"laplace"` (default) or `"map"`; see [Joint MAP](#joint-map-marginalapprox--map). |
| `cores` | Threads used for fitting |
| `trainingRows` | Rows used for estimation. See [Validation](#validation) |
| `personPreds` | Column names of ability covariates |
| `AitemPreds`, `BitemPreds`, `CitemPreds`, `DitemPreds` | Column names of item covariates |
| `itemSpecificBetas` | `FALSE` (default) for one coefficient per predictor, `TRUE` for one per item |
| `loadings` | Item x scale matrix. Fixed values, `NA` to estimate |
| `estimateAbilityCorr` | Estimate the latent correlation between scales |
| `ebayes` | `TRUE` estimates the prior hyperparameters from the data. Default `FALSE`: on 3PL/4PL data it ruins interval coverage |
| `dropPerfectScores` | Drops people and items all right or all wrong in the training rows before fitting |
| `keepInternals` | Needed by `itemInformation()` and the tidiers |
| `priors` | `TRUE`, `FALSE`, or `irtPriors(...)` to change some of the priors |
| `control` | `irtControl(...)`: how the fit is computed – `refine`, `certify`, `maxIter`, `tol`, `keepCovariance` (store each person’s posterior covariance; large), `diagnostics` (the optimiser trace for `plot(fit, "convergence")`), and the empirical-Bayes settings |

## Diagnostics and plots

`plot()` on a fit takes a `type`. Response curves come with the observed
proportions in ability bins and their Wilson intervals, so you are
comparing the model against the data. Items are chosen by their labels
in the data (here `1` to `120`), and in a multidimensional fit `scale`
names the dimension the same way:

``` r
plot(fit, type = "icc", items = 1:6)
```

<img src="man/figures/README-icc-1.png" alt="Six panels, one per item. Each shows the fitted 2PL response curve with binned observed proportions and their 95 percent Wilson intervals plotted over it, and the points track the curves. Item 2 is nearly flat, and item 3 rises only above ability 1, with every observed proportion near zero except the top bin's, about 0.3."  />

Item 2 barely discriminates, and item 3 does not start rising until the
top of the ability range, so almost nobody who saw it got it right.

Test information and the conditional standard error of measurement show
where the test actually measures:

``` r
plot(fit, type = "information")
```

<img src="man/figures/README-information-1.png" alt="Test information peaks near ability zero at about 25 and falls away symmetrically to about 3 at the edges; the conditional standard error of measurement, on the right axis, is a mirrored U with its minimum of about 0.20 at the same place."  />

A person-item map compares where the people are with where the items
are:

``` r
plot(fit, type = "wright")
```

<img src="man/figures/README-wright-1.png" alt="Two histograms on a common ability axis. Above, the estimated abilities, roughly normal about zero between -2.4 and 2.5. Below, the item locations, mostly between -2 and 2, with one item near -3.6, two near -2.5, and two beyond 2.4."  />

Items are placed at their location, the ability at which the curve is
half way up (`B / A`). The items cover the people, with a few beyond
them at both ends. Item 3, at 2.5, is past every estimated ability. A
location divides by the loading, so it is poorly determined where the
loading is small: the two items furthest out at the bottom load 0.44 and
0.13.

`itemFit()` gives infit and outfit in one pass over the responses, and
`reliability()` the empirical and marginal coefficients:

``` r
head(itemFit(fit))
#>   item   n     infit    outfit     outfit_t
#> 1    1 425 0.9573814 0.9445704  -0.80055920
#> 2    2 447 0.9987997 0.9992856   0.01161316
#> 3    3 462 1.0142976 0.3901862 -12.25569072
#> 4    4 443 0.9225688 0.8763292  -1.89974194
#> 5    5 470 0.9350618 0.8617171  -2.20408269
#> 6    6 469 0.8894705 0.8529915  -2.34974714
reliability(fit)
#>   scale mean_error_variance observed_variance empirical marginal  mean_sem
#> 1     1            0.170349         0.7984696 0.8241683 0.829651 0.4127336
```

Item 3 shows up here too, with an outfit far below 1: its responses are
more predictable than the model expects, because almost nobody who saw
it got it right.

`itemInformation()` gives per-item standard errors and an effective
parameter count. The default `method = "auto"` uses a fast closed-form
weight, and switches to differencing the analytic gradient (exact, but
two objective evaluations per parameter) when the projected cost fits
`time_budget`.

``` r
itemInformation(fit)
#> bigIRT item information: 120 items, blocks [B, A]
#> Standard errors are posterior (the fit is penalised by priors), by the exact method (the inverse of the convergence certificate's curvature).
#> Effective parameters: 231.3 of 240
#>        B                 A         
#>  Min.   :0.09503   Min.   :0.2120  
#>  1st Qu.:0.10487   1st Qu.:0.2292  
#>  Median :0.11335   Median :0.2391  
#>  Mean   :0.12684   Mean   :0.2590  
#>  3rd Qu.:0.12497   3rd Qu.:0.2670  
#>  Max.   :0.49735   Max.   :0.4774
```

`testInformation()` returns information and the conditional SEM on a
theta grid, and `empiricalICC()` returns the binned
observed-versus-expected table behind the first plot. Both are row-wise,
so they run at any data size.

### Convergence

Read this as numbers, not only as a picture. `checkConvergence()` splits
the gradient by parameter block, which is how you find a fit that
reports convergence but is stalled on one small block:

``` r
checkConvergence(fit)
#> bigIRT convergence: converged (certified)
#> Scaled total gradient: 6.098e-07 over 242 parameters
#> Certificate: certified -- 7.1e-06 nats of predicted gain left, under 0.001 (fast curvature, 2 evaluations)
#> Newton decrement: 1.424e-05  (objective still available: 7.122e-06)
#> Worst parameter: B[3] at 0.004 standard errors from stationary
#> 
#> By block:
#>   block   n      norm   max_abs       rms  share
#>       B 120 1.318e-02 7.576e-03 1.203e-03  53.4%
#>       A 120 1.232e-02 7.371e-03 1.125e-03  46.6%
#>  A_mean   1 2.178e-05 2.178e-05 2.178e-05   0.0%
#>  B_mean   1 2.089e-16 2.089e-16 2.089e-16   0.0%
```

`plot(fit, "convergence")` draws the optimiser’s trace: objective,
gradient norm, how far the item and person blocks moved, posterior
spread, time per evaluation, and relative improvement.

``` r
plot(fit, type = "convergence")
```

<img src="man/figures/README-convergence-1.png" alt="Six diagnostic panels against outer iteration: the objective and the gradient norm both descend to a floor, item and person parameter movement decays toward zero, the mean posterior SD falls from 0.50 to settle at 0.41 by the seventh iteration while the maximum stays near 0.61, the time per evaluation is small and irregular, and the relative improvement drops to zero after the first few iterations."  />

## Validation

`trainingRows` selects the rows used for estimation; everything else is
scored as holdout by `heldoutResponseMetrics()`.

``` r
unlist(heldoutResponseMetrics(fit))
#> heldout_responses          log_loss             brier               auc          accuracy 
#>      6000.0000000         0.5610035         0.1920232         0.7762407         0.6961667 
#>   item_base_brier 
#>         0.2196962
```

`informationCriteria()` gives AIC and BIC with the person parameters
correctly not counted, and `looIRT()` runs PSIS-LOO over draws from the
person posteriors.

``` r
informationCriteria(fit)
#>   criterion   df_type    n_type       df    value
#> 1       AIC effective      <NA> 233.2939 62560.43
#> 2       AIC   nominal      <NA> 242.0000 62577.84
#> 3       BIC effective   persons 233.2939 63867.09
#> 4       BIC   nominal   persons 242.0000 63933.26
#> 5       BIC effective responses 233.2939 64660.57
#> 6       BIC   nominal responses 242.0000 64756.35
```

**Whole people can be held out**, not just responses: a person with no
training response has the prior as their posterior, so their fitted
ability is exactly what their covariates predict. That is the design
that tests whether covariates say anything about somebody the model
never saw, and there is an example in [Covariates](#covariates) below.
Items are not symmetric here — every item must keep at least one
training response, since nothing else identifies it.

## Covariates

Ability covariates are column names passed to `personPreds`. They are
aligned to response rows, not to people, so a covariate may vary
*within* a person — which is what makes longitudinal designs work. Here
`ses` is fixed per person and `t_dev` is a person-centred time score,
giving a between-person and a within-person effect from one fit:

``` r
set.seed(7)
N <- 1500; J <- 150; per <- 24; occ <- 4L
A <- rlnorm(J, 0, .25); B <- rnorm(J, 0, 1)
theta <- rnorm(N); sesv <- rnorm(N)

d <- data.table(id = rep(seq_len(N), each = per))
d[, occasion := rep(seq_len(occ), length.out = .N), by = id]
d[, t_dev := (occasion - 1) / (occ - 1) * 2]
d[, t_dev := t_dev - mean(t_dev), by = id]    # varies only within a person
d[, ses := sesv[id]]                           # varies only between persons
d[, Item := sample.int(J, .N, replace = TRUE)]
d[, Scale := "s1"]

ability <- theta[d$id] + 0.4 * d$t_dev + 0.3 * d$ses
d[, score := rbinom(.N, 1, 1 / (1 + exp(-A[Item] * (ability - B[Item]))))]

fitcov <- fitIRT(d, pl = 2, cores = 2, marginalApprox = "laplace",
  personPreds = c("ses", "t_dev"),
  dropPerfectScores = FALSE, normalise = FALSE, verbose = 0)

rbind(estimated = drop(fitcov$covariateEffects$Ability), true = c(0.3, 0.4))
#>                 ses     t_dev
#> estimated 0.2803217 0.4145579
#> true      0.3000000 0.4000000
```

`fit$covariateEffects$AbilityStd` gives the same effects per standard
deviation of the predictor.

Item covariates work the same way through `AitemPreds`, `BitemPreds`,
`CitemPreds` and `DitemPreds`. With `itemSpecificBetas = FALSE` there is
one coefficient per predictor across all items, which is how you ask
whether a feature of an item — its position in the test, its format, its
language version — shifts difficulty in general:

``` r
fitb <- fitIRT(dat, pl = 2, marginalApprox = "laplace",
  BitemPreds = c("position", "isTranslated"))
fitb$pars$Bbeta
```

Two things to know when interpreting ability coefficients. The ability
mean is fixed at zero (`estMeans`), because location is pinned by either
the ability prior or the item difficulties and not both, so coefficients
are relative to that and there is no population offset to add back. And
an uncentred binary covariate is fine — its coefficient is then a
contrast against the reference group, which sits at the prior mean.

To ask whether the covariates say anything about people the model has
never seen, hold out whole people. Such a person has no likelihood, so
their ability is their covariate prediction and nothing else — which you
can check directly, comparing each person’s ability against their own
mean covariate values:

``` r
test_people <- sample(unique(d$id), 300)

fit_ho <- fitIRT(d, pl = 2, cores = 2, marginalApprox = "laplace",
  personPreds = c("ses", "t_dev"),
  trainingRows = which(!d$id %in% test_people),
  dropPerfectScores = FALSE, normalise = FALSE, verbose = 0)

pmean <- d[, .(ses = mean(ses), t_dev = mean(t_dev)), by = id]
pmean <- pmean[match(as.integer(fit_ho$personPars$id), pmean$id)]
pred  <- as.matrix(pmean[, .(ses, t_dev)]) %*% drop(fit_ho$pars$Abilitybeta)
gap   <- abs(as.numeric(fit_ho$pars$Ability) - as.numeric(pred))
held  <- as.integer(fit_ho$personPars$id) %in% test_people

c(held_out = max(gap[held]), in_training = max(gap[!held]))
#>    held_out in_training 
#>    0.000000    2.480324
```

Zero for the held-out people, and not for the others, whose abilities
their own responses inform.

Whether that prediction is worth anything is a separate question, and
one number cannot answer it — you need the same holdout without the
covariates to compare against:

``` r
fit_nocov <- fitIRT(d, pl = 2, cores = 2, marginalApprox = "laplace",
  trainingRows = which(!d$id %in% test_people),
  dropPerfectScores = FALSE, normalise = FALSE, verbose = 0)

rbind(
  `with covariates` = unlist(heldoutResponseMetrics(fit_ho))[c("log_loss", "auc")],
  `without`         = unlist(heldoutResponseMetrics(fit_nocov))[c("log_loss", "auc")])
#>                  log_loss       auc
#> with covariates 0.6043024 0.7392196
#> without         0.6139294 0.7246281
```

## Multiple dimensions

Give the data more than one `Scale` and the scales are fitted together.
Add `estimateAbilityCorr = TRUE` to estimate the latent correlation
rather than assume it:

``` r
trueR <- matrix(c(1, .7, .4,  .7, 1, .5,  .4, .5, 1), 3, 3)
set.seed(31)
simm <- simIRT(Nsubs = 2500, Nitems = 60, Nscales = 3,
  NitemsAnswered = c(10, 10, 10),
  AMean = 1, ASD = .2, BMean = 0, BSD = 1,
  logitCMean = -20, logitCSD = 0, logitDMean = 20, logitDSD = 0,
  AbilityCorr = trueR)

fitm <- fitIRT(simm$dat, pl = 2, cores = 2, marginalApprox = "laplace",
  estimateAbilityCorr = TRUE, ebayes = FALSE,
  dropPerfectScores = FALSE, normalise = FALSE, verbose = 0)

round(fitm$abilityPrior$corr, 2)
#>      [,1] [,2] [,3]
#> [1,] 1.00 0.68 0.36
#> [2,] 0.68 1.00 0.47
#> [3,] 0.36 0.47 1.00
```

**Report `fit$abilityPrior$corr`, not `cor(fit$pars$Ability)`.** The
correlation among ability point estimates is biased — downwards under an
independent prior, since each score is shrunk on its own, and upwards
under a correlated one, since the shrinkage pulls scores together.
Against the known truth:

``` r
rbind(estimate = fitm$abilityPrior$corr[lower.tri(trueR)],
      modes    = cor(fitm$pars$Ability)[lower.tri(trueR)],
      truth    = trueR[lower.tri(trueR)])
#>               [,1]      [,2]      [,3]
#> estimate 0.6828932 0.3593097 0.4746858
#> modes    0.8271897 0.4829154 0.6050073
#> truth    0.7000000 0.4000000 0.5000000
```

For structure within a scale set, pass a loading matrix. Fixed values
define the confirmatory pattern, `NA` entries are estimated, and rows
and columns are matched to item and scale ids by name:

``` r
L <- matrix(NA_real_, nrow = length(item_ids), ncol = length(scale_ids),
  dimnames = list(item_ids, scale_ids))
L[1, ] <- c(0.8, 0.2)   # fixed cross-loading
L[2, 2] <- 0            # fixed zero

fitL <- fitIRT(dat, pl = 2, loadings = L, marginalApprox = "laplace",
  estimateAbilityCorr = TRUE)
```

`loadingsFixed` takes over when you want an entry free at a chosen
starting value, or fixed at a value that is not `NA`.

`normaliseIRT(fit)` re-expresses a solution on a chosen latent mean and
SD, dimension by dimension, and `fitIRT(normalise = TRUE)` does the same
to the whole fit. Each dimension is rescaled on its own, so the loading
pattern and the latent correlation are kept, and the scale comes from
the latent distribution, not from the shrunk ability estimates. It sets
each solution’s own latent distribution to the target, so two fits share
a metric afterwards only if they describe the same population: fits to
different samples need their item parameters linked instead.

## Reporting and interop

`tidyIRT()` returns the item parameters as a tidy data frame, and with
broom installed `broom::tidy()`, `broom::glance()` and
`broom::augment()` work on a fit. Standard errors are carried onto the
reported parameter scale by the delta method, since discrimination is
estimated as a softplus pre-image and the asymptotes as logits:

``` r
subset(tidyIRT(fit, conf.int = TRUE), item %in% c("1", "2", "3"))
#>     item term    estimate  std.error   conf.low  conf.high
#> 1      1    A  0.79551111 0.12989482  0.5409219  1.0501003
#> 2      2    A  0.30365788 0.09296646  0.1214470  0.4858688
#> 3      3    A  1.75712257 0.35277856  1.0656893  2.4485558
#> 121    1    B -0.52041189 0.10900300 -0.7340538 -0.3067699
#> 122    2    B  0.03765114 0.09580780 -0.1501287  0.2254310
#> 123    3    B  4.39370416 0.49735146  3.4189132  5.3684951
```

`reportIRT(fit)` renders the whole set to a self-contained HTML report.

Statistics that need the wide matrix are better taken from `mirt`.
`as.mirt()` converts a fit into a fixed-parameter mirt object, which
opens `itemfit()`, `personfit()`, `M2()`, `residuals(type = "Q3")`,
`itemplot()` and `DIF()`. It refuses rather than attempts a fit too
large to hold in a matrix. Before returning, it checks every item’s
response curve in the mirt object against bigIRT’s own, and stops if any
probability differs, since a wrong translation would give diagnostics
that look entirely reasonable.

``` r
mo <- as.mirt(fit)
mirt::M2(mo)
mirt::residuals(mo, type = "Q3")
```

## Function reference

|  |  |
|----|----|
| `fitIRT()`, `irtControl()`, `irtPriors()` | Fit a model; its tuning and its priors |
| `simIRT()` | Simulate data in the expected format |
| `summary()`, `plot()`, `logLik()`, `vcov()`, `nobs()` | Standard methods on a fit; `?fitIRT` lists everything that takes one, `?plot.bigIRT_fit` the plots |
| `checkConvergence()`, `plot(fit, "convergence")` | Convergence |
| `itemInformation()`, `testInformation()` | Information and standard errors |
| `reliability()`, `itemFit()`, `empiricalICC()` | Measurement diagnostics |
| `heldoutResponseMetrics()` (responses), `heldoutPersonLogLik()`, `heldoutGain()` (persons), `informationCriteria()`, `looIRT()` | Validation and model comparison |
| `scoreContributions()`, `scoreTest()` | Score tests of DIF and ability covariates, without refitting |
| `modificationTests()`, `improveModel()`, `fitArgsFromSpec()` | Screen and build a model: covariates, DIF, asymptotes, dimensions; refit a specification |
| `wleIRT()` | Weighted-likelihood person scores |
| `normaliseIRT()` | Put a solution on a chosen latent mean and SD |
| `tidyIRT()`, `reportIRT()` | Reporting |
| `as.mirt()` | Hand a fit to mirt |

## Joint MAP (`marginalApprox = "map"`)

`marginalApprox = "map"` fits the joint posterior mode over item
parameters and abilities together, instead of integrating the abilities
out. It takes the same arguments as the Laplace estimator, apart from
`estimateAbilityCorr`, and returns the same object, so everything above
– standard errors, the convergence certificate, information criteria,
held-out scoring, the tidiers – works on it. Each evaluation solves
every person’s mode and differentiates the joint posterior there, which
needs no adjoint because the abilities are at their maximum, so a fit is
cheaper than a Laplace one and much cheaper than one refined by
quadrature.

Two things to know before using it. Its latent scale comes from the
priors, not the data: the likelihood is unchanged when every loading is
scaled up and every ability down, and the joint mode trades the persons’
ability prior against the items’ loading prior, so loadings come out
inflated and abilities shrunk, the more so the more persons there are
per item. Compare it with other fits only after linking the item
parameters. Normalising is not enough: `normaliseIRT()` warns on such a
fit, and on simulated 2PL data left loadings that had been 5.9 times the
generating values at 1.3 times them. Because its scale comes from the
priors, it also cannot estimate the latent correlation, and
`estimateAbilityCorr = TRUE` is an error under it. `logLik()` reports
the same model’s marginal likelihood at the MAP estimates, so
information criteria compare the two estimators on one scale.

Before 0.2.0 this estimator was called `"none"` and was a Stan model
optimised over every person and item coordinate at once; it is now C++
and runs through the same optimiser as the Laplace path. On the same
data the two implementations agree to the optimiser’s tolerance.

## Notes

- `sd(fit$pars$Ability)` is pinned near 1 by the ability prior in every
  fit, so it is not a common metric across fits and dividing by it does
  almost nothing. To compare two fits, either link the item parameters,
  or report a ratio of two quantities from the same fit so the metric
  cancels.
- `logLik(fit)` is the marginal log-likelihood. `fit$optim$logLik` is
  the optimiser objective, which differs from it by constants; use
  `logLik()` for anything comparative.
- `dev/laplace-objective.Rmd` in the source repository derives the
  objective and its gradient. It is written for someone changing the
  package, not for using it.
