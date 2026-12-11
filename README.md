
# bigIRT

<!-- badges: start -->

[![R-CMD-check](https://github.com/cdriveraus/bigIRT/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/cdriveraus/bigIRT/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

bigIRT fits binary item response models to large, sparse data in long
format, such as adaptive tests in which each person answers a small part
of a large item bank. It fits 1PL to 4PL models, in one or more
dimensions, with covariates on ability and on the item parameters. It
does not build the person-by-item matrix, so it can fit millions of
responses from hundreds of thousands of persons. For example, a
two-dimensional 2PL with person covariates and an estimated latent
correlation, fitted to 24.8 million responses from 163,046 students to
23,220 items of an online learning platform, took 39 minutes on 12 cores
(finished with second-order Laplace, `irtControl(refine = "laplace2")`).

By default the abilities are integrated out with a Laplace
approximation, refined by adaptive quadrature or a second-order
correction for the models where the Laplace approximation is biased, and
the item parameters have priors (`priors = FALSE` removes them). The
joint posterior mode of item parameters and abilities is also available.

| Feature | Details |
|----|----|
| **Models** | 1PL, 2PL, 3PL, 4PL |
| **Estimation** | Marginal likelihood with a Laplace approximation, refined where needed (`marginalApprox = "laplace"`, the default), or the joint posterior mode (`"map"`), with the same arguments and output |
| **Person covariates** | On ability, varying between *or within* a person |
| **Item covariates** | On any of the four item parameters, shared or item-specific |
| **Several dimensions** | Several scales at once, confirmatory loading patterns, estimated latent correlation |
| **Priors** | Fixed, or hyperparameters estimated from the data (`ebayes`) |
| **Validation** | Response-level or whole-person holdout, PSIS-LOO by response, AIC/BIC |
| **Diagnostics** | Item and test information, standard errors, empirical ICCs, infit/outfit, reliability, convergence by parameter block |
| **Tests** | Score tests of DIF and ability covariates, model building on held-out persons |
| **Export** | Conversion to `mirt`, `broom` methods, HTML report |

## Install

Installing from GitHub compiles C++ code, which on Windows needs
[Rtools](https://cran.r-project.org/bin/windows/Rtools/):

``` r
install.packages("remotes")  # once
remotes::install_github("cdriveraus/bigIRT")
```

Version 0.3.0 changes several arguments and some results from earlier
GitHub versions; see
[NEWS](https://github.com/cdriveraus/bigIRT/blob/main/NEWS.md).

## Data format

One row per response, with columns for the person, the item and the
score. The score must be numeric, 0 or 1. Items a person was not given
have no row. A scale column is needed only for more than one dimension,
and other columns can be used as covariates. The default column names
are `id`, `Item`, `score` and `Scale`; others are set by arguments, for
example `fitIRT(dat, id = "student", item = "code", score = "correct")`.

`simIRT()` generates data in this format. Here 2,000 persons each answer
30 of 120 items, 60,000 rows out of a possible 240,000:

``` r
library(bigIRT)

set.seed(1)
sim <- simIRT(Nsubs = 2000, Nitems = 120, NitemsAnswered = 30,
  ASD = .4, logitCMean = -20, logitCSD = 0)  # varied loadings, no guessing

dat <- as.data.frame(sim$dat)[c("id", "Item", "score")]
head(dat)
#>   id Item score
#> 1  1   46     1
#> 2  1  106     1
#> 3  1   20     1
#> 4  1  119     0
#> 5  1   68     0
#> 6  1   38     1
```

## Fitting

``` r
set.seed(2)
train <- sample(nrow(dat), 0.9 * nrow(dat))   # hold out a tenth of the responses

tm <- system.time(
  fit <- fitIRT(dat, pl = 2, trainingRows = train, cores = 2)
)

fit
#> bigIRT fit: Laplace | 2000 persons, 120 items, 1 dimensions
#> Objective: -29585.629815
#> Optimiser: strictly converged after 15 iteration(s) [certified]
#> Certificate: certified -- 7.1e-06 nats of predicted gain left, under 0.001 (fast curvature, 2 evaluations)
```

The fit took 1.4 seconds on two cores. If the status line does not say
`strictly converged`, check `fit$laplaceStatus` and
`checkConvergence(fit)` before using the results.

The model for a 2PL item is `P(correct) = logistic(A * ability - B)`, so
`B` is an intercept and `B / A` is the item’s location on the ability
scale. The 3PL and 4PL add a lower asymptote `C` and an upper asymptote
`D`: `P(correct) = C + (D - C) * logistic(A * ability - B)`.

`plot(fit, type = "icc")` draws each item’s response curve with the
observed proportion correct in groups of ability and its 95 per cent
Wilson interval. Items are chosen by their labels in the data (here `1`
to `120`):

``` r
plot(fit, type = "icc", items = 1:6)
```

<img src="man/figures/README-icc-1.png" alt="Six panels, one per item. Each shows the fitted 2PL response curve with binned observed proportions and their 95 percent Wilson intervals plotted over it, and the points track the curves. Item 2 is nearly flat, and item 3 rises only above ability 1, with every observed proportion near zero except the top bin's, about 0.3."  />

Item 2 has a low loading. Item 3 is very difficult: its curve rises only
at the top of the ability range, and few persons answered it correctly.

`summary()` reports the item parameters, their standard errors, the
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

### Recovery

`simIRT()` draws abilities from a standard normal distribution, and the
fit’s ability prior is standard normal, so the estimates are on the
scale of the generating values. `sim$itemPars` and `sim$personPars` have
the same columns as the fit’s tables (with `B` an intercept), so they
can be merged:

``` r
items   <- merge(sim$itemPars, fit$itemPars, by = "Item", suffixes = c(".true", ".fit"))
persons <- merge(sim$personPars, fit$personPars, by = "id", suffixes = c(".true", ".fit"))

c(A = cor(items$A.true, items$A.fit),
  B = cor(items$B.true, items$B.fit),
  Ability = cor(persons$Ability.true, persons$Ability.fit))
#>         A         B   Ability 
#> 0.9524335 0.9932352 0.9037664
sd(persons$Ability.fit)
#> [1] 0.8935713
```

The ability estimates are posterior modes, shrunk toward the prior mean,
so their SD is below 1.

### Output

| Element | Contents |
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

`fit$pars$pcorrect` and `fit$pars$p` are in the row order of the input
data, so the row numbers used for `trainingRows` index them. For
example, the Brier score of the held-out rows:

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

### Main arguments

| Argument | Meaning |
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
| `keepInternals` | Store the prepared data in the fit, for functions that need it later |
| `priors` | `TRUE`, `FALSE`, or `irtPriors(...)` to change some of the priors |
| `control` | `irtControl(...)`: how the fit is computed, such as `refine`, `maxIter`, `keepCovariance` and `diagnostics` (the optimiser’s history, for `plot(fit, "convergence")`) |

## Diagnostics and plots

Test information and the conditional standard error of measurement over
the ability range:

``` r
plot(fit, type = "information")
```

<img src="man/figures/README-information-1.png" alt="Test information peaks near ability zero at about 25 and falls away symmetrically to about 3 at the edges; the conditional standard error of measurement, on the right axis, is a mirrored U with its minimum of about 0.20 at the same place."  />

The person-item map shows the abilities and the item locations on one
axis:

``` r
plot(fit, type = "wright")
```

<img src="man/figures/README-wright-1.png" alt="Two histograms on a common ability axis. Above, the estimated abilities, roughly normal about zero between -2.4 and 2.5. Below, the item locations, mostly between -2 and 2, with one item near -3.6, two near -2.5, and two beyond 2.4."  />

Most items lie within the range of abilities. Item 3, at 2.5, is above
every estimated ability. Because the location divides by the loading, it
is imprecise when the loading is small: the two lowest items have
loadings of 0.44 and 0.13.

`itemFit()` gives infit and outfit, and `reliability()` the empirical
and marginal reliability:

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

Item 3 has an outfit well below 1: its responses are more predictable
than the model expects, because nearly all of them are wrong.

`itemInformation()` gives each item’s standard errors and the effective
number of parameters. By default it uses the curvature computed by the
fit’s convergence check, so it needs no further computation.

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
and expected proportions behind the response-curve plot. In a
multidimensional fit, `scale` chooses the dimension by its label.

### Convergence

`checkConvergence()` reports the final gradient by parameter block,
which shows whether one small block has not converged even when the
overall gradient is small:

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
#>  B_mean   1 1.310e-16 1.310e-16 1.310e-16   0.0%
```

A fit made with `control = irtControl(diagnostics = TRUE)` also stores
the optimiser’s history, and `plot(fit, "convergence")` plots it:
objective, gradient norm, change in the item and person parameters,
posterior SD, time per evaluation and relative improvement.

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
abilities as parameters since they are integrated out. `looIRT()` gives
approximate leave-one-out cross-validation of each response, with the
item parameters held at their estimates.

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

Whole persons can also be held out. A person with no training responses
has the prior as their posterior, so their ability estimate is the
prediction from their covariates. `heldoutPersonLogLik()` gives the
log-likelihood of the held-out persons’ responses, which measures how
well the model predicts persons not in the fit (see the example under
Covariates). Every item needs at least one training response.

## Covariates

Ability covariates are column names passed to `personPreds`. They are
matched to response rows, not to persons, so a covariate may vary within
a person, as in longitudinal data. Here `ses` is constant within person
and `t_dev` is a person-centred time score, so one fit estimates a
between-person and a within-person effect:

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

The ability mean is fixed at zero (`estMeans`), because either the
ability mean or the item intercepts set the location of the scale, not
both. Ability coefficients are relative to that mean. For an uncentred
binary covariate, the coefficient is the difference from the reference
group, which is at the prior mean.

To test whether the covariates predict ability for persons not in the
fit, hold out whole persons. A held-out person’s ability estimate is
then the prediction from their mean covariate values:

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

The difference is zero for the held-out persons. For the others it is
not, because their responses also inform their abilities.

To judge the prediction, compare the held-out persons’ log-likelihood
with that of the same holdout fitted without covariates. `gain` is the
difference in nats, summed over the held-out persons, and `z` its ratio
to its standard error:

``` r
fit_nocov <- fitIRT(d, pl = 2, cores = 2,
  trainingRows = which(!d$id %in% test_people))

unlist(heldoutGain(heldoutPersonLogLik(fit_nocov), heldoutPersonLogLik(fit_ho)))
#>      gain         z 
#> 62.303474  4.627304
```

Item covariates are given the same way, through `AitemPreds`,
`BitemPreds`, `CitemPreds` and `DitemPreds`. They are also matched to
response rows, so they can vary within an item, such as the position at
which the item was given. Here the responses from the first example are
simulated again, 0.03 logits harder for each later position:

``` r
set.seed(3)
dat2 <- dat
dat2$position <- ave(dat2$id, dat2$id, FUN = seq_along)  # order within person
dat2$score <- rbinom(nrow(dat2), 1,
  plogis(qlogis(sim$dat$pcorrect) - 0.03 * dat2$position))

fitb <- fitIRT(dat2, pl = 2, cores = 2, BitemPreds = "position")
fitb$pars$Bbeta
#>        position
#> [1,] 0.03100925
```

With `itemSpecificBetas = FALSE` (the default) there is one coefficient
for all items; `TRUE` gives one per item.

## Multiple dimensions

When the scale column has more than one value, the scales are fitted
together and the correlation between them is estimated:

``` r
trueR <- matrix(c(1, .7, .4,  .7, 1, .5,  .4, .5, 1), 3, 3)
set.seed(31)
simm <- simIRT(Nsubs = 2500, Nitems = 60, Nscales = 3,
  NitemsAnswered = c(10, 10, 10), ASD = .2,
  logitCMean = -20, logitCSD = 0, AbilityCorr = trueR)

fitm <- fitIRT(simm$dat, pl = 2, cores = 2)

round(fitm$abilityPrior$corr, 2)
#>      [,1] [,2] [,3]
#> [1,] 1.00 0.68 0.36
#> [2,] 0.68 1.00 0.47
#> [3,] 0.36 0.47 1.00
```

**Report `fit$abilityPrior$corr`, not `cor(fit$pars$Ability)`.** The
correlation of the ability estimates is biased by shrinkage: downwards
under an independent prior, upwards under a correlated one. Compared
with the true values:

``` r
rbind(estimate = fitm$abilityPrior$corr[lower.tri(trueR)],
      modes    = cor(fitm$pars$Ability)[lower.tri(trueR)],
      truth    = trueR[lower.tri(trueR)])
#>               [,1]      [,2]      [,3]
#> estimate 0.6828932 0.3593097 0.4746858
#> modes    0.8271897 0.4829154 0.6050073
#> truth    0.7000000 0.4000000 0.5000000
```

For other loading patterns, give a loading matrix with the item labels
as row names and the scale labels as column names. Numbers are fixed
loadings and `NA` entries are estimated. Here items 1 to 60 measure
scale 1, 61 to 120 scale 2 and 121 to 180 scale 3, and the loadings of
scale 3 are fixed at 1:

``` r
L <- matrix(0, 180, 3, dimnames = list(1:180, 1:3))
L[cbind(1:180, rep(1:3, each = 60))] <- NA  # each item on its own scale
L[121:180, 3] <- 1                          # scale 3 loadings fixed at 1

fitL <- fitIRT(simm$dat, pl = 2, cores = 2, loadings = L)
fitL$itemPars[c(1, 61, 121), ]
#>     Item         A          B C D       A_1       A_2 A_3
#> 1      1 0.9430525  0.9150926 0 1 0.9430525 0.0000000   0
#> 61    61 0.6837219 -0.6656387 0 1 0.0000000 0.6837219   0
#> 121  121 1.0000000  1.3441833 0 1 0.0000000 0.0000000   1
```

An `NA` off an item’s own scale gives a cross-loading. With
cross-loadings the latent correlation cannot be estimated, so it is held
at `AbilityCorr`. `loadingsFixed` sets which loadings are fixed, so a
free loading can start at the value in `loadings`.

`normaliseIRT(fit)` rescales a solution to a chosen latent mean and SD
on each dimension, and `fitIRT(normalise = TRUE)` does the same for the
whole fit. The loading pattern and the latent correlation are unchanged.
Two fits are on the same scale afterwards only if they describe the same
population; fits to different samples need their item parameters linked.

## Reporting and export

`tidyIRT()` returns the item parameters as a data frame. With broom
installed, `broom::tidy()`, `broom::glance()` and `broom::augment()`
also work on a fit. Standard errors are converted to the reported scale
by the delta method:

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

`reportIRT(fit)` writes a self-contained HTML report of the fit.

Statistics that need the full person-by-item matrix are available from
`mirt`. `as.mirt()` converts a fit into a mirt object with every
parameter fixed, for `itemfit()`, `personfit()`, `M2()`,
`residuals(type = "Q3")` and `itemplot()`. It stops if the matrix would
be too large, and checks that every item’s response curve in the mirt
object matches the fit. For DIF, use `scoreTest()`;
`vignette("score-tests")` has a worked example.

``` r
mo <- as.mirt(fit)
mirt::M2(mo)
mirt::residuals(mo, type = "Q3")
```

## Function reference

| Function | Purpose |
|----|----|
| `fitIRT()`, `irtControl()`, `irtPriors()` | Fit a model; estimation settings; priors |
| `simIRT()` | Simulate data in the expected format |
| `summary()`, `plot()`, `logLik()`, `vcov()`, `nobs()` | Standard methods on a fit; `?fitIRT` lists every function that takes a fit, `?plot.bigIRT_fit` the plots |
| `checkConvergence()`, `plot(fit, "convergence")` | Convergence |
| `itemInformation()`, `testInformation()` | Information and standard errors |
| `reliability()`, `itemFit()`, `empiricalICC()` | Measurement diagnostics |
| `heldoutResponseMetrics()` (responses), `heldoutPersonLogLik()`, `heldoutGain()` (persons), `informationCriteria()`, `looIRT()` | Validation and model comparison |
| `scoreContributions()`, `scoreTest()` | Score tests of DIF and ability covariates, without refitting |
| `modificationTests()`, `improveModel()`, `fitArgsFromSpec()` | Screen and build a model: covariates, DIF, asymptotes, dimensions; refit a specification |
| `wleIRT()` | Weighted-likelihood person scores |
| `normaliseIRT()` | Put a solution on a chosen latent mean and SD |
| `tidyIRT()`, `reportIRT()` | Reporting |
| `as.mirt()` | Convert a fit to a mirt object |

## Joint MAP (`marginalApprox = "map"`)

`marginalApprox = "map"` fits the joint posterior mode of item
parameters and abilities, instead of integrating the abilities out. It
takes the same arguments and returns the same kind of object, so all of
the functions above work on it. It is faster, particularly compared with
a Laplace fit refined by quadrature.

Its latent scale is set by the priors, not the data. The likelihood does
not change when every loading is multiplied by a constant and every
ability divided by it, so the scale of the joint mode depends on the
ability prior and the loading prior. Loadings are larger than the true
values, more so with more persons per item. Compare a MAP fit with other
fits only after linking the item parameters; normalising does not
correct it. For the same reason it cannot estimate the latent
correlation. `logLik()` gives the marginal likelihood at the MAP
estimates, so information criteria compare the two estimators.

## Notes

- Every fit sets the latent SD to 1 through the ability prior, and the
  SD of the ability estimates is smaller because of shrinkage. Neither
  shows whether two fits are on the same scale. To compare two fits,
  link the item parameters, or compare ratios of quantities from the
  same fit, in which the scale cancels.
- `logLik(fit)` is the marginal log-likelihood. `fit$optim$logLik` is
  the optimiser’s objective, which includes the priors; use `logLik()`
  for comparisons.
