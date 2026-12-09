# bigIRT tidy-up backlog (2026-11-02, main @ 08131e6)

Line-level detail behind the phased plan. **[V]** = checked against the code
in this session. **[R]** = traced by a review agent and not yet confirmed. Per
CLAUDE.md, every [R] bug needs a test that fails on the current code before
anyone believes it or fixes it.

Baseline: `R CMD check --no-manual --ignore-vignettes` gives 0 errors and
1 WARNING (data.table built under 4.6.1, environmental). There is one
own-code compiler warning (laplace_backend.cpp:427 sign-compare). Tests in
CRAN mode: 711 pass, 62 skip, 42 of them "empty test", in 40 s.

## Progress (branch `review-fixes`, 2026-11-02)

Fixed, each with a test that fails on the old code:
- wleIRT
- testInformation(scale)
- EB held-out rows
- itemDat columns
- the closing-warning text
- par_scale SD lookup
- dropPerfectScores by-reference columns
- the four unguarded native entry points

Also done:
- stan_corsqrt finite-difference gradient tests (they pass, and a mismatch
  check shows they can fail)
- Makevars header dependencies (verified: touching a header recompiles all
  objects)
- simIRT.R dead block removed

### Second round (branch `triage`, 2026-11-02)

Each of the [R] reports below was tested before it was believed.

Confirmed and fixed, each with a test that fails on the old code:
- simIRT personPars at K > 1, and the legacy item-predictor merge
- scoreTest row-level ability tests with whole-person holdouts, and the DTF
  flag set
- improveModel with NA covariates, and the checkpoint fingerprint (data
  digest plus build)
- normalise at K > 1 losing labels, and its SEs, which now refuse
- estMeans validation
- AbilityStd and AStd divisors
- vcov(item) shape; IRTcurve's return; glanceIRT's repeated logLik; looIRT
  and the RNG (bigIRT_local_seed)
- the fixed-ability logLik constant, -7.25 per fixed person (C++)
- the clipped-person log-determinant slope, 85 per cent beta-gradient error
  (C++ plus R)

Reported but NOT a bug:
- "Fully fixed item bank has no logLik": logLik equals the free fit's, with
  df = 0.

Removed:
- the legacy C++ item objective and the ungrouped fused kernel
- the adjoint/logdet scale knobs
- BIGIRT_LOCALITY_ORDER
- the alternating-backend diagnostics fields
- bigIRT.debug.direct
- three dev-only options (now constants)
- marginalApprox aliases
- 'stan_corsqrt', now 'cpc'

### Third round (2026-11-02, after "do it, no deprecation")

- fitIRT's 39 tuning and prior arguments are now irtControl() and
  irtPriors(), with no aliases. The tests and the analysis scripts were
  migrated by a parse-tree rewriter. Of the analysis scripts, 42 files in
  map-vs-laplace/, model-building/ and score-tests/ changed, with originals
  in the workspace repository's first commit (bigIRT/, c56a781; the migration is the next commit). paper/ and old/ were left as
  historical records.
- The threading branch is merged: allocation-free kernels, bit-identical
  results.
- The `*_beta_row` arguments and arrays are dropped. Bit-identical results,
  24 bytes a response less.
- fitIRT data preparation is extracted to bigIRT_fit_prepare(). Bit-identical
  results.
- File-level NOT_CRAN guards became top-level or per-test skip_on_cran().
  CRAN mode now reports 81 skips and no empty tests.

### Fourth round (branch `structure`, 2026-11-02, "do the still open too")

Every item gives bit-identical results on the seven golden fits.

- The fitIRT status is decided once (bigIRT_fit_status_finalise) and
  reported once (bigIRT_fit_status_warnings).
- bigIRT_laplace_context() is the one context constructor. The objective
  builds one kernel-argument list per evaluation.
- The direct_block_fg longjmp is fixed: the person step and the item block
  are static C++ functions, with a thin guarded wrapper for R where R calls
  them.
- src/bigirt_common.h holds inv_logit, softplus, the clamp, the loading
  link and the R-array view.
- optimize_direct is now an evaluator environment, bigIRT_laplace_polish and
  bigIRT_laplace_refine, with no `<<-`.
- File splits, verified as pure moves by a multiset of deparsed top-level
  expressions:
  - laplaceBackend.R gave up laplaceLayout.R, laplaceFit.R and laplaceEB.R.
  - fitIRT.R gave up links.R, normalise.R, compare.R and fitMethods.R, and
    dropPerfectScores went to prepare.R.
  - scoreTest.R and improveModel.R came out of scores.R and modify.R.
- testthat edition 3:
  - expect_equivalent became expect_equal(ignore_attr = TRUE), and
    check.attributes became ignore_attr.
  - `tol =` became `tolerance =`. Under 3e, `tolerance` comes after `...`,
    so `tol` would have been ignored and the comparison run at 1.5e-8.
  - The `scale = 1` absolute comparisons use a helper,
    expect_equal_abs(). 3e drops `scale` with only a warning, which would
    have made them relative.
  - Under 3e, `x <- expect_warning(f())` gives x the warning, not f()'s
    value. The three such calls became `expect_warning(x <- f())`.
  - 2e's compare.numeric also passed any pair whose elements all differed
    by less than `tolerance` in absolute terms, whatever the relative
    difference. Seven recovery checks depended on that fallback: on main's
    build as on this branch, each passes under 2e and fails under 3e. They
    now state the absolute bound they were enforcing, expect_within().
    The fits themselves were unchanged.

### Fifth round (branch `options`, 2026-11-02, "do the rest too")

- No options(bigIRT.*) are left (D, below): fourteen are irtControl()
  settings, one is improveModel(checkpointCompress), and three test
  switches are internal arguments. Entry points stop on any set
  bigIRT.* option. test-control-plumbing.R follows each setting to its
  consumer and asserts the difference it makes.
- A whole-fit golden check (every element of 17 fit objects) replaced
  the seven-fit estimate check for refactors. It caught one regression
  the narrow check could not see: a duplicated argument made every
  certificate "unknown" without changing an estimate.
- bigIRT_item_blocks (R/itemBlocks.R) is the B/A/C/D table (C, below).
- fitIRT() is 461 lines; its output assembly is in R/fitAssemble.R.
- Partial clipping has an exact gradient (bigirt_clip_inverses). The
  approximation it replaced missed central differences by 3e-4 on item
  parameters and 55 per cent on the correlation, on a 3PL design with
  lucky guessers, and left such a fit 3.2 nats short.
- Found on the way: the Laplace gradient carries an O(jitter) gap against
  its value on some slots (1.3e-6 relative on a within-person
  coefficient at the default jitter of 1e-6, 5e-8 at 1e-8). It comes from
  the regularised precision, is not new, and is below every tolerance
  that matters; noted, not changed.

### Sixth round (branch `scaling`, 2026-11-03, "do the open items and
### improve parallel scaling")

Scaling, on large fits only (the user: "don't chase it on small models"):
- The kernels rebuilt the person index on every call, serially (15.6 ms at
  four million responses, twice per evaluation); they borrow the row
  context's. The row context held 1-d arrays, which the wrappers copied
  every evaluation; it holds plain vectors. Once-per-fit serial work that
  grew with the data went: per-person solve() for the SDs, per-response
  transform slopes in the certificate, a dead response-length cfunc in the
  output, six repeated duplicated() calls and a character recode in
  preparation. With an estimated correlation (K > 1), three per-evaluation R
  loops or copies over persons went too (prior array, row-term wrappers,
  the correlation curvature). Profiles and timings in NEWS.
- What is left is the kernels themselves, 9 to 10 times faster at 16
  threads on a VM whose plain compute loops get 13.9 and whose read
  bandwidth saturates near 60 GB/s at 12 threads; and, once per fit, the
  row context build and the output step's response-length tables (each
  about 0.7 s at four million responses).

C: R/basis.R (one basis, one categorical rule; the score tests' basis
dropped rows with a missing value), bigIRT_icc(), and in C++ the covariate
term and gradient, jittered Cholesky and PSD rebuild, shared. The smaller
R helpers listed under C were mostly done in earlier rounds (with_seed is
bigIRT_local_seed, P0_at is down to two copies); the AGQ do.call sites
remain, each with arguments of its own.

E: certify split from certifyBudget; gradTol/tolScale documented as
labels; cores default from the affinity mask and the thread setting
restored; the scale column optional; specArgs() and heldoutGain()
exported and the 43 model-building ::: calls migrated; three Fisher-weight
helpers unexported; broom by delayed registration (R >= 3.6.0); held-out
functions labelled by unit. Declined, with reasons:
- Renaming exports to one naming scheme: it breaks every analysis script
  for no change in what the functions do.
- IRTic(): not a duplicate of AIC()/BIC(); it adds effective degrees of
  freedom and BIC on responses.
- checkMirtBridge() into as.mirt(check = TRUE): it also checks a mirt fit
  the user supplies, so folding it in removes nothing.
- "Absent" is NULL at the interface; the body still converts to NA for its
  is.na() tests, which is internal.

G: tests drop ::: (428 uses; the runner now sees the namespace as R CMD
check does), the in-file library() and cores globals, and use
bigIRT_laplace_context() where five built a context by hand (the gradient
test that mismatches paramisations on purpose, and the EB fixture, keep
theirs); test-loo.R (which never called looIRT) went into
test-trainingRows.R, the two mirt-loadings files into one,
test_fixedItemPars.R and the two test-laplace-direct-* files renamed; the
two gated tests comparing Laplace with unlinked joint MAP deleted. Build
flags trimmed (C++14 verified), long counters made ptrdiff_t. All branches
but main and every stale worktree removed (user's instruction); unmerged
tips were agq-finish-metric f660cce, aigarbage 9858332,
person-pred-split 9a760ae, slip 083dd20. dev/*.html untracked; stale
workspace files in bigIRT/archive/.

Still open: a user-facing vignette (the README is the getting-started
guide for now), condensing NEWS at release, and the C++ items under C not
taken here (the response kernel partly rewritten per backend, the Newton
solve in lap and map, the prior passed as K x K x N).

Still open after round two (as below unless struck, and above):
- The `*_beta_row` arrays are passed to every kernel and never read. They
  are worth 0.5 to 1.9 GB on Mindsteps, but removing them is a positional
  argument change to four entry points. Do it after the `threading` branch
  is merged or dropped.
- direct_block_fg calls two guarded entry points, whose R error longjmps
  over its C++ objects. Split them into plain C++ functions plus thin
  wrappers.
- Partial clipping at K > 1 is still the documented approximation: the
  gradient zeroes the whole log-determinant term.
- Restructuring: split fitIRT() (1,240 lines), one context constructor, one
  kernel-argument bundle, split the large files, shared C++ headers.
- API: group fitIRT's 72 arguments into priors/control lists. This would
  break every analysis script, so it wants the user's go-ahead.
- Tests: testthat 3e plus skip_on_cran instead of the 45 file-level NOT_CRAN
  guards; a golden-output fixture before the refactors.
- External scripts still using the removed aliases (they now fail loudly):
  - paper/Submission2/R/{install_cluster,thread_check,validate_extraction_layer}.R
  - rscripts/{bigmirt_scaling_fitcode,normaliseMIRTtest}.R
  - dles_testscript_simple{,2}.R

New findings from this work:
- test-laplace-direct-predictors.R is gated on
  `BIGIRT_ENABLE_EXPERIMENTAL_DIRECT_PREDICTORS`, which nothing sets, so its
  3 tests never run.
- bigirt_lib5 was an empty shell from Oct 29 on. Scripts fell back to
  win-library's 0.1.9.

On "stan_corsqrt" against ctsem's corsqrt:
- bigIRT's `"stan_corsqrt"` is canonical partial correlations (Stan's
  cholesky_corr, identical to ctsem `sdpcor2cov(tanh(.))`), not ctsem's
  `constraincorsqrt1`.
- It round-trips every correlation matrix to 1e-16.
- On a Gaussian likelihood from the identity it reached 36/36 targets at
  K = 3, 5, 9. Old corsqrt missed 2/12 at K = 9.
- ctsem's expm map also reached 36/36, with about 35% fewer evaluations at
  K = 9.
- Rename the value; there is no need to switch.

---------------------------------------------------------------------------

## A. Correctness

### Confirmed [V]

- **wleIRT uses the difficulty form.** R/wleIRT.R:52-55 computes
  `logistic(A (theta - B))`, but `fit$itemPars$B` is an intercept
  (`a'theta - b`). It is also wrong in other ways:
  - It ignores D, cross-loadings and covariates.
  - It loops over every row of `fit$prepared`, held-out rows included.
  - That loop costs O(N x Nobs) (`%in%` per person).

  test-wleIRT-mirt.R cannot catch any of this (A about 1, cor > .5). The
  paper's sims_all.R calls wleIRT, so check which reported numbers depend on
  it.
- **`testInformation(scale=)` is a no-op.** R/measurement.R:39 filters on
  `ip$Scale`, which itemPars never has (R/fitIRT.R:3007). At K > 1 it also
  sums each item's own-scale information on one grid.
- **The correlation gradient test never covers the default parameterisation.**
  Every finite-difference gradient test uses `"normalized_chol"`
  (test-laplace-direct-gradients, test-agq, test-laplace2, test-map,
  test-signed-loadings, test-ability-beta-map). The default is
  `laplaceCorrParam = "stan_corsqrt"`. This is the 2PL-only lesson again.
- **EB counts held-out rows.** The EB update builds its rows from
  `seq_len(sdat$Nobs)` (R/fitIRT.R:2513), not
  `bigIRT_laplace_training_rows(sdat)`, which is the row_context default.
  Held-out rows therefore add design information to the hyperparameter
  update.
- **itemDat must carry both B and C.** R/fitIRT.R:2064 does
  `itemSetup[setupRows, c('B','C') := itemDat[, c('B','C')]]`, so `pl = 2`
  with `itemDat(Item, A, B)` errors. [R] Separately, `itemDat$A` is dropped
  when `loadings` is also given (2066-2095).
- **The final warning mislabels the failure.** A pure `numerical_failure`
  prints "stopped with person-mode failures" (R/fitIRT.R:3129-3140).
- **par_scale never finds item-predictor names.** `sdat$AitemPreds` and the
  rest are integer column indices (R/fitIRT.R:2228), so
  `intersect(prednames, colnames(ipred))` at R/laplaceBackend.R:957 is always
  empty and the SD falls back to 1. This affects conditioning only, not the
  value or gradient. The fix changes optimisation paths, so re-run the
  dev/optim timing cells.
- **Four native entry points have no BEGIN_RCPP/END_RCPP:**
  - `laplace_direct_block_fg` (laplace_backend.cpp:2516)
  - `laplace_corr_grad` (2641, which has Rcpp::stop at +29 and +32)
  - `laplace_item_objective` (1172)
  - `person_covariance` (person_covariance.cpp:14)

  An exception thrown there terminates the R session instead of raising an
  error. `direct_block_fg` also calls two guarded entry points, whose R error
  longjmps over its live Rcpp objects.
- **`dropPerfectScores()` writes into the caller's table.** It adds
  `__bigIRT_counts__`, `itemMean` and `personMean` by reference
  (R/fitIRT.R:996-1003). fitIRT is safe because it passes a copy; direct
  callers are not.

### Reported, needing a failing test first [R]

Post-estimation:
- scoreTest(parameters = "Ability") with a row-level covariate and
  whole-person holdout: at scores.R:1946 `rowsum` has one entry per person
  with training rows, while `tabulate(.., nrow(P))` has one per person, so
  the vectors recycle.
- scoreTest's `dtf` set is hard-coded to `p_fdr < .05` (scores.R:1560), not
  `purifyAlpha` or `anchor == FALSE`.
- NA covariates in improveModel get through `bigIRT_modify_basis`
  (modify.R:470-481), then `qr()` errors in `modify_unspanned` (1256) outside
  any tryCatch. scoreTest's own adjust basis treats NA differently
  (scores.R:1743).
- improveModel checkpoint fingerprint (modify.R:1108) records only nrow and
  column names, with no data hash and no package version. That is the
  mixed-version cache trap.
- `vcov(fit, "item")` returns a PxPxJ array (inference.R:564).
- `IRTcurve(plot = TRUE)` returns NULL.
- `glanceIRT` can trigger `itemInformation("auto")` three times.
- `looIRT` calls set.seed without restoring it.

simIRT:
- On the legacy path with item predictors at Nscales > 1, `merge(Item =
  1:Nitems)` is an inner join (simIRT.R:624), so items of scale >= 2 lose all
  their rows.
- `sim$personPars` at K > 1 holds dimension 1 only (simIRT.R:663-667). The
  merge recipe in CLAUDE.md would then compare X1 alone.

fitIRT:
- `normalise = TRUE` at K > 1 strips the names from `pars$B` (fitIRT.R:2940),
  and leaves `Bpars`, `invspApars`, `optim$par`, `internals$state` and the
  certificate covariance on the old metric.
- `AbilityStd` divides by the SD of the shrunken point estimates (fitIRT.R:3051).
  `AStd` divides by the SD of the whole loading matrix, structural zeros
  included.
- `estMeans` is not validated: typos are ignored silently, and `'ability'`
  together with `'B'` is accepted (2259-2263).
- A fully fixed item bank exits early (laplaceBackend.R:1741) with no
  logLik.
- Post-fit evaluations use jitter 1e-6, not the fit's `laplaceJitter`
  (inference.R:15, certify.R:1144). The fit does not store its jitter or
  person tolerance.
- An item whose rows carry different Scale values takes the scale of its
  first row (2035).
- `constrained_pars` takes A/B/C/D from each item's first row
  (laplaceBackend.R:2742), so with within-item predictors `itemPars` depends
  on row order.

C++:
- **Clipped persons get a mismatched gradient.** The item kernel zeroes the
  log|H| terms, but the person-covariate kernels and the correlation adjoint
  still use `dwl_deta`. Two sites:
  - laplace_backend.cpp:525, 678, 714, 839, 965
  - laplace_backend.cpp:2691

  Test with finite differences on a 4PL with a within-person covariate and a
  clipped person.
- **Fixed abilities shift the Laplace logLik.** It carries an extra
  0.5 log(1/jitter) per fixed person-dimension, and counts 2pi over all K
  (lap:1595, 1628, 2379, 2618). AGQ counts only the free dimensions
  (agq:444). The gradient is unaffected, but logLik is not comparable across
  estimators or across personDat fixings.
- **Hidden Fisher fallback.** When the final factorisation fails,
  laplace_backend.cpp:2398-2422 silently retries one person with the Fisher
  curvature. That is the kind of switch CLAUDE.md warns about, so it needs a
  decision: keep and count it, or clip.
- Clip counters are double counted: the person step and the item kernel both
  count the same person, while MAP and l2 never count. l2's `skipped` mixes
  clipped persons with real skips (l2:298).
- MAP status 5 quietly installs identity/jitter precision (map:458), where
  Laplace errors.
- The probability clamp at 1e-12 (lap:99, agq:138, map:146) flattens the
  value while the gradient stays non-zero. That bites on runaway step items.

---------------------------------------------------------------------------

## B. Dead and vestigial code

R:
- **R/simIRT.R:1-230.** Lines 16-165 are an `if(F){}` block (setwd to a
  Seafile path, an undefined `selectItem`), and 171-181 are commented out.
  `simResponse`, `simPersons`, `simItems` and `inv_log1p_exp` are used only
  inside that block. `inv_logit` and `dfunc` duplicate fitIRT.R:4,47 and win
  by collation order.
- `checkP` (fitIRT.R:131) is used only by test_fixedItemPars.R, and its
  else-branch is unreachable.
- **Alternating-backend leftovers:**
  - About 15 history and status fields that are always NA or constant
    (laplaceBackend.R:1831-1859; fitIRT.R:2716, 2837-2875).
  - The stability panel in plotLaplaceDiagnostics (fitIRT.R:1079-1100). Its
    "Direct-Laplace" message fires on every fit.
  - `direct_objective` is always TRUE, and `initialized_from` is wrong under
    startFrom.
- `bigIRT_laplace_prior_precision_array` (laplaceBackend.R:145) duplicates
  `prior_mats()`.
- The null-context branch of `direct_objective` (laplaceBackend.R:1271) is
  unreachable.
- Unused parameters: `eps`, `prior_precision_matrix`, `tau_old`.
- Placeholders that are overwritten straight away (laplaceBackend.R:2751).
- Unreachable checks: `"max_outer_iter"` (fitIRT.R:3103) and
  `is.null(laplaceCertify)` (2461).
- globals.R: `clms` is unused. Generic names such as `p`, `n`, `z`, `set`,
  `source` and `item` mask real undefined-variable NOTEs package-wide.
- `@import methods` is unused, and `@import mize` pulls in a whole namespace
  for one call.
- NAMESPACE:35 has a stray "Generated by roxygen2" line, though the file is
  hand-maintained.

C++:
- `laplace_item_objective` (lap:1002-1290) is a legacy kernel that no
  production path runs. Its finite-difference test (test-laplace.R:23-75) is
  2PL-only, so it certifies nothing that ships.
- `laplace_person_beta_fused` (lap:791) is unreachable: every row_context sets
  `person_row_order`.
- The `adjoint_scale` and `logdet_scale` holders (lap:1348, 1743, 2597) are
  still in the C++, though CLAUDE.md says they are gone.
- The `*_beta_row` arrays are copied into the Laplace and AGQ kernels and
  never read (lap:1415, agq:278). R builds them for every row context: about
  0.5 GB on Mindsteps maths at K = 3, and about 1.9 GB at 80M rows. [R]
- `getenv("BIGIRT_LOCALITY_ORDER")` (lap:1822) is undocumented, and its
  comment points at a note that does not exist.
- `item_block_objective` is registered in init.c but called only from C++.
- Stale comments:
  - lap:1239, 2253, 2326, 2398, 2468, 481
  - agq:832
  - l2:263

Stan remnants:
- The CI workflow comment ("compile Stan models").
- The `"stan_corsqrt"` value name.
- `constrained_pars`.
- Deprecation text in fitIRT.

---------------------------------------------------------------------------

## C. Duplication worth one helper each

R:
- **One context constructor.** It is built in four places (laplaceBackend.R:1271,
  1720; inference.R:21; mapBackend.R:135), plus by hand in eight test files.
  The correlation parameterisation lives in both `state$laplaceCorrParam` and
  `context$corr_paramization`. certify.R and mapBackend.R fall back to
  `normalized_chol` against fitIRT's `stan_corsqrt` default.
- **One kernel-argument bundle.**
  - About 35 arguments are spelled out four times in `direct_objective`, and
    again in scores.R:186.
  - The Fisher calls take 43 positional arguments (laplaceOptimizer.R:615).
  - The 0-column predictor workaround appears three times.
- **One B/A/C/D parameter-block table** (sd field, mean, meanSD, fixed flag).
  It is spelled out in about 7 places across fitIRT, certify and
  laplaceBackend.
- **Smaller helpers:**
  - `with_seed()`: 6 copies in scores.R and modify.R.
  - `P0_at`: 6 copies.
  - Person means of row predictors: 5 copies.
  - AGQ pass `do.call`: about 9 copies.
  - Person-mode re-solve: 4 copies.
  - Ridge-retry Cholesky: 3 copies.
  - Finite-difference metric columns: 4 copies.
- **Basis builders**: three of them (score_basis, score_adjust_basis,
  modify_basis), with different NA and centring rules and five
  "few values -> factor" thresholds.
- **Item curves** are written out about six times in R (IRTcurve, the plot
  ICC, testInformation, checkMirtBridge, simResponse, wleGradComplete).

C++:
- R-array view: 5 copies (BigIRTOwnedVector, AgqVec, MapVec, FbVec, L2Vec).
- Link transforms with chain factors: 6 copies.
- `beta_term`: 6 copies, and `beta_grad`: 5 copies.
- `inv_logit`: 6 copies, and softplus: 6 copies.
- The response kernel is partly rewritten in agq, map, fb, pc and l2.
  Inside lap, the person-covariate kernels compute p, r and grad_eta and then
  call `bigirt_row_terms`, which computes them again.
- Newton mode solve: lap and map.
- PSD clip: 3 copies.
- Jittered Cholesky: 9 copies.
- Parallel reduction boilerplate and the gradient output list: 4 copies.
- The prior is passed as KxKxN, filled by copying one KxK matrix N times.

---------------------------------------------------------------------------

## D. Hidden switches: 22 `options(bigIRT.*)` plus 1 env var

Turn into constants (dev-only):
- `agq_switch_gain`
- `fisher_refresh`
- `agq_fixed_nodes`
- `debug.direct` (remove)
- `BIGIRT_LOCALITY_ORDER`

Turn into explicit internal `impl=` arguments (test hooks):
- `dense_impl`
- `blockdiag_impl`
- `corr_metric`
- `score_repeat_cov`

Promote to documented control fields:
- `corr_max` (also duplicated as a message default at fitIRT.R:2819)
- `certify_escalate`
- `certify_dense_max`
- `runaway_slope`
- `runaway_probe_items`
- `saturation_floor`
- `agq_nodes3`
- `agq_default_inflate`
- `agq_eb_rounds`
- `laplace2_floor`
- `dense_metric_max_par`
- `fisher_max_nnz`
- `checkpoint_compress`

`laplace_metric = "none"` duplicates `laplaceOptimizer = "mize"`.

---------------------------------------------------------------------------

## E. API surface

fitIRT has 72 formals. Proposed grouping:
- `priors`: 15 arguments carrying Stan data-block names (`invspAMeandat`,
  `BMeandat`, `logitCMeandat`, ...). `AMeanSD` and `AbilityMeanSD` are
  documented wrongly: they are hyperprior SDs on the means.
- `control`: `laplaceOptimizer`, `laplaceOuterIter`, `laplaceTol`,
  `laplaceGradTol`, `laplaceTolScale`, `laplacePolish`, `laplacePersonTol`,
  `laplaceJitter`, `laplaceCertify`, `laplaceCorrParam`.
- `ebayes`: `ebayes`, `ebayesMethod`, `ebayesIter`, `ebayesCoarse`,
  `ebayesMinSD`, `ebayesmultiplier`.
- `refine`: `laplaceRefine`, `agqNodes`, `agqPoints`.
- Output: `laplaceKeepCovariance`, `laplaceDiagnostics`, `laplacePlot`,
  `laplacePlotEvery`, `keepInternals`, `verbose`.

Other fitIRT argument problems:
- `laplaceGradTol` and `laplaceTolScale` never reach the optimiser; they only
  relabel `converged` when the certificate gives no verdict.
- `marginalApprox` aliases `"none"`, `"laplace_fast"` and `"laplace_direct"`
  are still used by about 30 test files and the laplace-objective vignette.
- Several defaults are computed from `dat`. They are lazy promises that only
  work because `rm(dat)` comes after `sdat`.
- "Absent" is spelled two ways: NA for `personDat`, `itemDat`, `loadings`,
  `loadingsFixed` and `laplacePolish`; NULL elsewhere.
- `cores = 6` ignores nproc, and `setThreadOptions` is never restored.
- `scale` is a required column even for 1D data.
- `laplaceCertify` is overloaded: logical, "fast", "exact" or a number of
  seconds.

Exports:
- Three held-out functions in two files, none of whose names says its unit:
  `heldoutLogLik` (persons), `heldoutMetrics` (responses) and `looIRT`.
- `IRTic` duplicates `AIC()` and `BIC()`.
- `personCovarianceMatrices`, its `_R` variant and `rowLoadingsToSparse` are
  unused by the package. They use Fisher weights, and `_R` is a test oracle.
- `checkMirtBridge` could become `as.mirt(check = TRUE)`. Done (December
  2026, with eight other exports made internal; see NEWS).
- Naming mixes an IRT prefix (IRTcurve, IRTic), an IRT suffix (wleIRT,
  looIRT, tidyIRT) and neither (scoreTest, itemInformation). Arguments mix
  snake_case and camelCase, and `items` means positions in some functions and
  labels in others.
- broom methods are registered in `.onLoad` (tidiers.R:248) rather than by
  delayed S3method in NAMESPACE. Delayed registration needs R >= 3.6, but
  DESCRIPTION says >= 3.5.
- README's function reference omits scoreTest, scoreContributions,
  modificationTests, improveModel and heldoutLogLik.

improveModel:
- Specs depend on `base$commonEffects`, which they do not carry.
- `model-building/` makes 73 `bigIRT:::` calls in 37 scripts
  (`modify_build`, `modify_gain`, `modify_asymptotes`, `modify_shape`,
  `score_setup`). These want exported `specArgs()` / `refitSpec()` /
  `heldoutGain()`, and a `bigIRT_spec` class that embeds its base.

---------------------------------------------------------------------------

## F. Structure: long functions and file splits

Longest R functions:
- fitIRT: about 1,240 lines (fitIRT.R:1907-3146), with 19 phases. Its
  status is built twice, and the `reason` is rewritten after the certificate
  warning has gone out.
- optimize_direct: 604 lines. Its refinement controller shares about 13
  variables through `<<-` across 8 closures.
- improveModel: 488 lines.
- direct_objective: 368 lines.
- simIRT: 248 lines.
- score_refit_ability: 234 lines.

Longest C++ functions:
- person_step_block entry: 624 lines.
- MapWorker: 370 lines.
- AgqWorker: 339 lines.
- The lap person worker: 315 lines.

Proposed R files:
- links.R: `afunc`, `cfunc`, `dc_dx`, `row_ability`, the item coordinates
  (now in inference.R and fitIRT.R).
- prepare.R: `bigIRT_prepare_data()`, a pure function covering fitIRT phases
  2-8.
- fitIRT.R: the driver, plus `bigIRT_fit_status()` and
  `bigIRT_build_output()`.
- compare.R: normaliseIRT, normaliseMIRT, extractMIRTpars, compareIRTmodels
  (now fitIRT.R:167-958).
- native.R: every `.Call` wrapper.
- laplace{Params,Rows,Objective,Fit,Output}.R and ebayes.R, from
  laplaceBackend.R.
- reference-*.R: R oracles used only by tests (`person_row_terms_R`, the R
  metric path, `personCovarianceMatrices_R`).
- scores-{setup,ability,contrib,fluct,test}.R and
  modify-{heldout,screens,spec,improve,checkpoint}.R.

Proposed C++ headers:
- `bigirt_view.h`
- `bigirt_model.h`: ItemModel, `row(o)` and ItemGrad.
- `irt_kernel.h`
- `person_mode.h`: Newton, PSD clip, pinning, jittered Cholesky, returning a
  per-person clipped flag.
- `bigirt_parallel.h`

laplace_backend.cpp splits into person, item, beta, correlation and
inference files. After that:
- Pass lists instead of 33-50 positional arguments.
- Pass the prior as KxK.
- Optionally, fuse the person and item passes per person, as MAP does.

---------------------------------------------------------------------------

## G. Tests, build, repository

Tests:
- 45 of the 64 test files sit inside a file-level
  `if(identical(Sys.getenv("NOT_CRAN"), "true") ...)`. In CRAN mode they
  define nothing, and the result says so nowhere. Move to testthat 3e
  (`Config/testthat/edition: 3`) and per-test `skip_on_cran()`.
- Remove the in-file `library(bigIRT)` and `cores = 2` globals.
- Drop `:::`, which tests do not need: about 260 uses.
- Fix the 42 empty tests.
- Merge overlapping files: test-loo / test-looIRT, test-laplace /
  test-laplace-direct-*, and test-mirt-loadings-core / -runtime. Rename
  test_fixedItemPars.R.
- Add helper-fixtures.R to replace the eight hand-built contexts.

Build:
- Makevars has no header dependencies. With in-place `R CMD INSTALL .`, an
  edited `.h` can link stale `.o` files: person_covariance.o is dated Oct 8
  beside Oct 16 objects. Add `$(OBJECTS): $(wildcard *.h)` to both Makevars,
  or install with `--preclean`. Do this before any header refactor.
- Flag cleanup: CXX17 is not needed; `EIGEN_NO_DEBUG` repeats NDEBUG;
  `RCPP_PARALLEL_USE_TBB=1` is already the default.
- `long` is 32-bit on Windows (agq:382, fb:447). Fine at current sizes.

Branches and worktrees:
- 17 branches are merged into main and can go.
- Unmerged:
  - `threading`: 2 commits, including 78e545e, "no heap allocation per
    response" (+140/-88 in lap). Rebase or merge it before any C++ refactor.
  - `person-pred-split` (WIP).
  - `agq-finish-metric` (WIP; its result was negative).
  - `aigarbage` (March).
  - `slip` (2023).
- Four worktrees live under AppData/Local/Temp/bigirt-wt.

History:
- The pack is 11.5 MiB. Rplots.pdf (4.6 MB) and the Stan .o files are in
  history but are now ignored. Not worth a rewrite.
- dev/laplace-mirt-comparison.html (1.4 MB) is still tracked.

Workspace (bigIRT/, outside the repo):
- Stale files: bigIRT_0.1.8.tar.gz (4.8 MB), dles_*.R, `floor`,
  tmp_lib_predictors/, rscripts/.
- Old handoff and review notes. Move them to an `archive/`.

Docs:
- vignettes/laplace-objective.Rmd is written for developers, still uses
  `laplace_direct`, and carries a superseded banner. Move it to inst/docs or
  dev.
- The package has no user-facing getting-started or model-building vignette.
- NEWS.md runs to 38 KB of development essays. Condense it at release.
- fitIRT's roxygen is 628 lines; it shrinks once the arguments are grouped.

---------------------------------------------------------------------------

## Do not touch

- The PSD clip (do not turn it back into a switch).
- The Fisher metric in the Newton step and in the optimiser metric.
- The observed-Hessian Laplace curvature.
- Free-abilities-only log|H|.
- `dropPerfectScores = FALSE`.
- The `.999` correlation bound.
- `importFrom(RcppParallel, RcppParallelLibs)`.
- The hand-written init.c.
