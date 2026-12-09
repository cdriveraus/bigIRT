
# bigIRT

<!-- badges: start -->

[![R-CMD-check](https://github.com/cdriveraus/bigIRT/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/cdriveraus/bigIRT/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

Item response theory for large, sparse data in long format. bigIRT fits
binary 1PL to 4PL models by marginal maximum likelihood, with a Laplace
approximation to the integral over abilities. It works through the data
one response at a time and never builds the person-by-item matrix, so it
handles millions of responses from hundreds of thousands of people.

\| \|

|  |  |
|----|----|
| **Models** | 1PL, 2PL, 3PL, 4PL |
| **Estimation** | Marginal ML with a Laplace approximation (`marginalApprox = "laplace"`, the default), or the joint posterior mode (`"map"`), with the same arguments and output |
| **Person covariates** | On ability, varying between *or within* a person |
| **Item covariates** | On any of the four item parameters, shared or item-specific |
| **Several dimensions** | Several scales at once, confirmatory loading patterns, estimated latent correlation |
| **Priors** | Fixed, or hyperparameters estimated from the data (`ebayes`) |
| **Validation** | Response-level or whole-person holdout, PSIS-LOO, AIC/BIC |
| **Diagnostics** | Item and test information, standard errors, empirical ICCs, infit/outfit, reliability, convergence by parameter block |
| **Interop** | Conversion to `mirt`, `broom` tidiers, HTML report |

## Install

``` r
install.packages("bigIRT")
```

The development version is on GitHub. Installing it compiles C++ code,
which on Windows needs
[Rtools](https://cran.r-project.org/bin/windows/Rtools/):

``` r
remotes::install_github("cdriveraus/bigIRT")
```

## The data

One row per response, with a person column, an item column, a binary
score and, for more than one dimension, a scale column. Any other column
can be used as a covariate. `simIRT()` generates data in this shape:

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
    trainingRows = train,
    control = irtControl(diagnostics = TRUE),  # keep the optimiser's history
    cores = 2)
)

fit
#> bigIRT fit: Laplace | 2000 persons, 120 items, 1 dimensions
#> Objective: -29585.629815
#> Optimiser: strictly converged after 15 iteration(s) [certified]
#> Certificate: certified -- 7.1e-06 nats of predicted gain left, under 0.001 (fast curvature, 2 evaluations)
```

That is 1.3 seconds for 60,000 responses on two cores. Check the status
line: if it does not say `strictly converged`, look at
`fit$laplaceStatus` and `checkConvergence(fit)` before using the
results.

`summary()` collects the item parameters, their standard errors, the
effective number of parameters, reliability and the held-out prediction:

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

The simulation and the fit both have standard normal abilities, so the
estimates can be compared directly with the generating values.
`sim$itemPars` and `sim$personPars` are shaped like the fit’s own tables
(with `B` an intercept, as `fitIRT()` reports it), so the comparison is
a merge:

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
| `fit$covariateEffects` | Covariate effects on ability, as estimated (`$Ability`) and standardised (`$AbilityStd`) |
| `fit$pars$Abilitybeta` | Person-covariate coefficients, as estimated |
| `fit$pars$Bbeta`, `$Abeta`, `$Cbeta`, `$Dbeta` | Item-covariate coefficients |
| `fit$pars$pcorrect` | Probability of a correct answer, per response, in the data’s row order |
| `fit$pars$p` | Probability of the observed response, per response |
| `fit$abilityPrior$corr` | Latent correlation between scales |
| `fit$personPosterior` | Person modes, precisions, covariances, per-person convergence |
| `fit$laplaceStatus` | Convergence status, iterations, stop reason |
| `fit$optim$logLik` | Optimiser objective. For a likelihood use `logLik(fit)` |

`fit$pars$pcorrect` and `fit$pars$p` are in the row order of the data
you passed in, so the row numbers used for `trainingRows` index them.
Scoring the held-out rows by hand gives what `heldoutResponseMetrics()`
reports:

``` r
heldout <- setdiff(seq_len(nrow(dat)), train)
brier <- mean((dat$score[heldout] - fit$pars$pcorrect[heldout])^2)

c(by_hand = brier, heldoutResponseMetrics = heldoutResponseMetrics(fit)$brier)
#>                by_hand heldoutResponseMetrics 
#>              0.1920232              0.1920232
```

Other row-level output (`b_row`, `eta_row`, `row_ability`,
`fit$prepared`) is in the internal order, sorted by person;
`fit$pars$originalRow` maps between the two.

### Arguments worth knowing

|  |  |
|----|----|
| `pl` | 1 to 4. Number of item parameters |
| `marginalApprox` | `"laplace"` (default) or `"map"`; see Joint MAP below |
| `cores` | Threads used for fitting |
| `trainingRows` | Rows used for estimation; see Validation below |
| `personPreds` | Column names of ability covariates |
| `AitemPreds`, `BitemPreds`, `CitemPreds`, `DitemPreds` | Column names of item covariates |
| `itemSpecificBetas` | `FALSE` (default) for one coefficient per predictor, `TRUE` for one per item |
| `loadings` | Item x scale matrix. Fixed values, `NA` to estimate |
| `estimateAbilityCorr` | Estimate the latent correlation between scales. By default it is estimated when each item loads on one scale |
| `ebayes` | `TRUE` estimates the prior hyperparameters from the data. Off by default: on 3PL and 4PL data the estimated priors are too narrow and intervals cover too rarely |
| `keepInternals` | Keeps the prepared data in the fit, for calculations that need it again |
| `priors` | `TRUE`, `FALSE`, or `irtPriors(...)` to change some of the priors |
| `control` | `irtControl(...)`: how the fit is computed, such as `refine`, `maxIter`, `keepCovariance` and `diagnostics` (the optimiser’s history, for `plot(fit, "convergence")`) |

## Diagnostics and plots

`plot()` on a fit takes a `type`. Response curves are drawn with the
observed proportions correct in groups of ability and their Wilson
intervals, so the model is compared with the data. Items are chosen by
their labels in the data (here `1` to `120`), and in a multidimensional
fit `scale` names the dimension the same way:

``` r
plot(fit, type = "icc", items = 1:6)
```

<img src="man/figures/README-icc-1.png" alt="Six panels, one per item. Each shows the fitted 2PL response curve with binned observed proportions and their 95 percent Wilson intervals plotted over it, and the points track the curves. Item 2 is nearly flat, and item 3 rises only above ability 1, with every observed proportion near zero except the top bin's, about 0.3."  />

Item 2 barely discriminates, and item 3 does not start rising until the
top of the ability range, so almost nobody who saw it got it right.

Test information and the conditional standard error of measurement show
where along the ability range the test measures well:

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

`itemInformation()` gives each item’s standard errors and the effective
number of parameters. By default they come from the curvature the fit’s
convergence check already computed, so they cost nothing.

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

`testInformation()` returns the information and the conditional standard
error on a grid of abilities, and `empiricalICC()` the table of observed
and expected proportions behind the first plot.

### Convergence

`checkConvergence()` splits the final gradient by parameter block, which
finds a fit that is stuck in one small block even when the overall
gradient looks small:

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
#>  B_mean   1 3.541e-16 3.541e-16 3.541e-16   0.0%
```

`plot(fit, "convergence")` draws the optimiser’s progress: objective,
gradient norm, how far the item and person parameters moved, posterior
spread, time per evaluation and relative improvement.

``` r
plot(fit, type = "convergence")
```

<img src="man/figures/README-convergence-1.png" alt="Six diagnostic panels against outer iteration: the objective and the gradient norm both descend to a floor, item and person parameter movement decays toward zero, the mean posterior SD falls from 0.50 to settle at 0.41 by the seventh iteration while the maximum stays near 0.61, the time per evaluation is small and irregular, and the relative improvement drops to zero after the first few iterations."  />

## Validation

`trainingRows` selects the rows used for estimation, and
`heldoutResponseMetrics()` scores the rest.

``` r
unlist(heldoutResponseMetrics(fit))
#> heldout_responses          log_loss             brier               auc          accuracy 
#>      6000.0000000         0.5610035         0.1920232         0.7762407         0.6961667 
#>   item_base_brier 
#>         0.2196962
```

`informationCriteria()` gives AIC and BIC, which do not count the
abilities as parameters since they are integrated out, and `looIRT()`
gives approximate leave-one-out cross-validation by person.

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

Whole people can be held out, not just responses. A person with no
training response has the prior as their posterior, so their fitted
ability is what their covariates predict. This tests whether the
covariates say anything about people the model has not seen; there is an
example under Covariates below. Every item, though, needs at least one
training response, since nothing else identifies its parameters.

## Covariates

Ability covariates are column names passed to `personPreds`. They are
matched to response rows, not to people, so a covariate may vary within
a person, as it does in longitudinal data. Here `ses` is fixed per
person and `t_dev` is a person-centred time score, giving a
between-person and a within-person effect from one fit:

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

fitcov <- fitIRT(d, pl = 2, cores = 2, personPreds = c("ses", "t_dev"))

rbind(estimated = drop(fitcov$covariateEffects$Ability), true = c(0.3, 0.4))
#>                 ses     t_dev
#> estimated 0.2803217 0.4145579
#> true      0.3000000 0.4000000
```

`fit$covariateEffects$AbilityStd` gives the same effects standardised by
the covariate’s SD and the latent ability SD.

Item covariates work the same way through `AitemPreds`, `BitemPreds`,
`CitemPreds` and `DitemPreds`. With `itemSpecificBetas = FALSE` there is
one coefficient per covariate across all items, which asks whether a
feature of an item (its position in the test, its format, its language
version) shifts difficulty in general:

``` r
fitb <- fitIRT(dat, pl = 2, BitemPreds = c("position", "isTranslated"))
fitb$pars$Bbeta
```

The ability mean is fixed at zero (`estMeans`), because either the
ability mean or the item intercepts set the location of the scale, not
both. Ability coefficients are relative to it, and there is no
population mean to add back. An uncentred binary covariate is fine: its
coefficient is then a contrast against the reference group, which sits
at the prior mean.

To ask whether the covariates say anything about people the model has
not seen, hold out whole people. Such a person has no likelihood, so
their ability is their covariate prediction, which can be checked
against each person’s mean covariate values:

``` r
test_people <- sample(unique(d$id), 300)

fit_ho <- fitIRT(d, pl = 2, cores = 2, personPreds = c("ses", "t_dev"),
  trainingRows = which(!d$id %in% test_people))

pmean <- d[, .(ses = mean(ses), t_dev = mean(t_dev)), by = id]
pmean <- pmean[match(as.integer(fit_ho$personPars$id), pmean$id)]
pred  <- as.matrix(pmean[, .(ses, t_dev)]) %*% drop(fit_ho$pars$Abilitybeta)
gap   <- abs(as.numeric(fit_ho$pars$Ability) - as.numeric(pred))
held  <- as.integer(fit_ho$personPars$id) %in% test_people

c(held_out = max(gap[held]), in_training = max(gap[!held]))
#>    held_out in_training 
#>    0.000000    2.480324
```

Zero for the held-out people, and not for the others, whose own
responses inform their abilities.

Whether that prediction is any good needs a comparison: the same holdout
without the covariates.

``` r
fit_nocov <- fitIRT(d, pl = 2, cores = 2,
  trainingRows = which(!d$id %in% test_people))

rbind(
  `with covariates` = unlist(heldoutResponseMetrics(fit_ho))[c("log_loss", "auc")],
  `without`         = unlist(heldoutResponseMetrics(fit_nocov))[c("log_loss", "auc")])
#>                  log_loss       auc
#> with covariates 0.6043024 0.7392196
#> without         0.6139294 0.7246281
```

## Multiple dimensions

With more than one value in the scale column, the scales are fitted
together, and the correlation between them is estimated:

``` r
trueR <- matrix(c(1, .7, .4,  .7, 1, .5,  .4, .5, 1), 3, 3)
set.seed(31)
simm <- simIRT(Nsubs = 2500, Nitems = 60, Nscales = 3,
  NitemsAnswered = c(10, 10, 10),
  AMean = 1, ASD = .2, BMean = 0, BSD = 1,
  logitCMean = -20, logitCSD = 0, logitDMean = 20, logitDSD = 0,
  AbilityCorr = trueR)

fitm <- fitIRT(simm$dat, pl = 2, cores = 2)

round(fitm$abilityPrior$corr, 2)
#>      [,1] [,2] [,3]
#> [1,] 1.00 0.68 0.36
#> [2,] 0.68 1.00 0.47
#> [3,] 0.36 0.47 1.00
```

**Report `fit$abilityPrior$corr`, not `cor(fit$pars$Ability)`.** The
correlation of the ability estimates is biased by shrinkage: downwards
under an independent prior, upwards under a correlated one. Against the
known truth:

``` r
rbind(estimate = fitm$abilityPrior$corr[lower.tri(trueR)],
      modes    = cor(fitm$pars$Ability)[lower.tri(trueR)],
      truth    = trueR[lower.tri(trueR)])
#>               [,1]      [,2]      [,3]
#> estimate 0.6828932 0.3593097 0.4746858
#> modes    0.8271897 0.4829154 0.6050073
#> truth    0.7000000 0.4000000 0.5000000
```

For other loading patterns, pass a loading matrix. Numbers are fixed
loadings, `NA` entries are estimated, and rows and columns are matched
to item and scale labels by name:

``` r
L <- matrix(NA_real_, nrow = length(item_ids), ncol = length(scale_ids),
  dimnames = list(item_ids, scale_ids))
L[1, ] <- c(0.8, 0.2)   # fixed cross-loading
L[2, 2] <- 0            # fixed zero

fitL <- fitIRT(dat, pl = 2, loadings = L)
```

`loadingsFixed` frees a loading at a chosen starting value, or fixes
one.

`normaliseIRT(fit)` puts a solution on a chosen latent mean and SD,
dimension by dimension, and `fitIRT(normalise = TRUE)` does the same to
the whole fit. The loading pattern and the latent correlation are kept.
Two fits share a scale afterwards only if they describe the same
population; fits to different samples need their item parameters linked
instead.

## Reporting and interop

`tidyIRT()` returns the item parameters as a tidy data frame, and with
broom installed `broom::tidy()`, `broom::glance()` and
`broom::augment()` work on a fit. Standard errors are converted to the
reported scale by the delta method:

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

`reportIRT(fit)` writes all of this to a self-contained HTML report.

Statistics that need the full person-by-item matrix are available from
`mirt`. `as.mirt()` converts a fit into a mirt object with every
parameter fixed, for `itemfit()`, `personfit()`, `M2()`,
`residuals(type = "Q3")`, `itemplot()` and `DIF()`. It refuses data too
large for the matrix, and checks that every item’s response curve
matches the fit’s before returning.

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

`marginalApprox = "map"` fits the joint posterior mode of item
parameters and abilities, instead of integrating the abilities out. It
takes the same arguments and returns the same kind of object, so
everything above works on it, and it is faster, especially against a
Laplace fit finished by quadrature.

Its latent scale comes from the priors, not the data. The likelihood
does not change when every loading is multiplied by a number and every
ability divided by it, and the joint mode settles that trade between the
ability prior and the loading prior. Loadings come out larger than the
truth, more so with more persons per item. Compare a MAP fit with other
fits only after linking the item parameters; normalising does not
correct it. For the same reason it cannot estimate the latent
correlation. `logLik()` gives the marginal likelihood at the MAP
estimates, so information criteria compare the two estimators.

## Notes

- The ability prior holds `sd(fit$pars$Ability)` near 1 in every fit, so
  it is not a common scale across fits. To compare two fits, link the
  item parameters, or compare ratios of quantities from the same fit, in
  which the scale cancels.
- `logLik(fit)` is the marginal log-likelihood. `fit$optim$logLik` is
  the optimiser’s objective, which includes the priors; use `logLik()`
  for comparisons.
