## Grouped fitIRT() arguments: how the fit is computed (irtControl) and the
## prior (irtPriors). Until November 2026 these were 39 separate arguments of
## fitIRT(), named after the Stan data block they once filled (invspAMeandat,
## logitCSD, laplaceOuterIter, ...).
##
## Both constructors return only the fields the caller set, and fitIRT() fills
## the rest from the constructor's own defaults. That keeps modifyList() honest:
## improveModel() merges its own settings with the caller's, and a full list of
## defaults on either side would silently override the other.

#' Settings for how fitIRT computes the fit
#'
#' Everything here changes how the estimate is computed or what is kept, not
#' the model. Pass the result as `fitIRT(control = )`; only the settings given
#' are recorded, the rest take the defaults shown.
#'
#' @param optimizer Character. Optimiser, under either estimator.
#'   \code{"fisher"} (default) is L-BFGS whose initial inverse Hessian is
#'   shaped by the Fisher information of the marginal likelihood, including
#'   the coupling between items that runs through the persons, and which stops
#'   when the predicted gain in log-likelihood falls below \code{tol}
#'   nats. \code{"mize"} is the previous path: mize's L-BFGS stopping on the
#'   change in objective, followed by the block-Newton polish. Measured on
#'   simulated 2PL to 4PL designs, the Fisher path needed about a third of the
#'   objective evaluations and half the time, and ended closer to the optimum.
#'   It builds the information as a sparse matrix, and falls back to
#'   \code{"mize"} when that would exceed about 5e7 nonzeros.
#' @param maxIter Integer. Maximum optimiser iterations, under
#'   either estimator. This is a fallback limit rather than the primary
#'   convergence criterion. Default is 500.
#' @param tol Numeric. Optimiser tolerance, under either estimator.
#'   Under \code{optimizer = "fisher"}
#'   it is the predicted remaining gain in log-likelihood, in nats, at which
#'   the optimiser stops; under \code{"mize"} it is mize's absolute tolerance
#'   on the change in objective and on the gradient norm. Default is 1e-4
#'   (1e-3 until September 2026): the predicted gain is itself an estimate,
#'   and at 1e-3 the block-diagonal metric ended 1.1e-3 to 1.3e-3 nats short of
#'   the optimum in 6 of 18 large fits; at 1e-4, none of 18 ended more than
#'   2e-4 short, for 3 to 5 per cent more time.
#' @param gradTol Numeric. A reporting threshold, not a stopping rule: the
#'   optimiser never reads it. Where the certificate gives no verdict
#'   (\code{certify = FALSE}, or skipped over its budget), a fit counts as
#'   converged when its item-block gradient norm, divided by the denominator
#'   \code{tolScale} selects, is below this, or when the optimiser's
#'   predicted gain is below \code{tol}. An absolute norm grows with the
#'   number of item parameters and of responses, which is why it is scaled.
#'   The raw and the scaled norm are in \code{laplaceStatus} either way.
#'   Default is 1e-4.
#' @param tolScale Character. What the gradient norm compared against
#'   \code{gradTol} is divided by; like \code{gradTol}, it labels a fit and
#'   does not steer it (\code{tol} is the optimiser's own, unscaled
#'   predicted-gain criterion under \code{optimizer = "fisher"}).
#'   \code{\"relative\"} (the default, and the historical behaviour) divides
#'   the raw gradient norm by the size of the objective. Because the
#'   objective grows with the number of responses, the same nominal
#'   tolerance becomes laxer as data grow: on several million responses a
#'   relative change of 1e-3 is an absolute change in the thousands, and a
#'   fit can stop while it is still moving. \code{\"per_obs\"} divides by the
#'   number of responses instead, so the quantity thresholded is the
#'   gradient per response and does not depend on data size. Prefer it when
#'   comparing fits across designs of very different sizes, but note that it
#'   is far stricter at large N: a tolerance chosen for \code{\"relative\"}
#'   should not be carried over unchanged.
#' @param polish Integer. Maximum block-Newton polish steps taken after
#'   the quasi-Newton optimizer stops, on the final fit only. L-BFGS gives up
#'   early on large problems: at eight million responses it reported no further
#'   progress while a single Newton step still recovered 146 units of objective.
#'   The curvature is the per-item information already used for standard errors,
#'   so a step costs one closed-form assembly and a short backtracking search.
#'   Applies to \code{optimizer = "mize"} only -- the Fisher-shaped
#'   optimizer has no polish stage, because it already reaches the optimum
#'   L-BFGS gives up short of. Default is \code{NA}, meaning the optimiser's
#'   own choice: 8 under \code{"mize"}, none under \code{"fisher"}. Set to 0 to
#'   disable under \code{"mize"}; an explicit nonzero value under
#'   \code{"fisher"} is refused rather than silently ignored.
#' @param personTol Numeric. Newton tolerance for person-mode updates in
#'   \code{"laplace"}: the gradient norm at which each person's mode solve
#'   stops. The objective is a sum over persons, and every mode is solved from
#'   where the previous evaluation left it, so this sets how much the value
#'   depends on the path that led to it. At 1e-4 the same point evaluated from
#'   different warm starts differed by about 1e-3 nats at 5,000 persons and 1e-2
#'   at 40,000 -- above the optimiser's own stopping tolerance
#'   (\code{tol}). At 1e-6 it is about 1e-5 and 1e-4, for 3 to 5 per
#'   cent more time per fit. Default is 1e-6 (1e-4 before September 2026).
#' @param certify \code{TRUE}, \code{FALSE}, \code{"fast"} or
#'   \code{"exact"}. How to certify
#'   convergence on the Laplace path, on the curvature of the objective the
#'   fit ended on (Laplace, or the refined marginal). The optimiser's own
#'   stopping rule is a limited-memory estimate of the same quantity and
#'   cannot see a transform that has gone flat, where the gradient and the
#'   curvature vanish together (a correlation parked at 1.000 with a gradient
#'   of exactly zero); the certificate can.
#'
#'   The fit is certified when the predicted gain
#'   \eqn{\frac{1}{2} g' H^{-1} g} is below ten times \code{tol} nats,
#'   no direction has negative curvature, and stepping along the directions
#'   with no curvature gains nothing; a discrimination, asymptote or latent
#'   correlation whose transform has gone flat is pulled back towards its
#'   live range, and a fit that gains from that is not a maximum. An item
#'   whose response function has run off -- a loading steeper than
#'   \code{runawaySlope} logits per ability SD, or
#'   an intercept that many logits beyond every ability within four SDs,
#'   which unregularised fits (\code{priors = FALSE}) can reach -- makes the
#'   verdict \code{"diverged"}: its parameters are named in the reason and in
#'   \code{laplaceStatus$diverged} (item, parameter, value, and what pulling
#'   the item back along its own ray gained), and \code{converged} is
#'   \code{FALSE}. That table is filled, and the reason set to
#'   \code{"diverged"}, even when the certificate is off.
#'   \code{converged} follows the verdict, \code{laplaceStatus$certificate}
#'   holds it, and the default standard errors of \code{\link{itemInformation}},
#'   \code{summary()} and \code{tidyIRT()} come from its curvature.
#'
#'   \code{TRUE} or \code{"fast"} (the default): each item's block of the
#'   Hessian in one quadrature pass, its own covariate coefficients
#'   (\code{itemSpecificBetas}) included, the parameters shared across items by
#'   differencing, items coupled through those, which drops only the coupling
#'   between two items through the persons who answered both. It takes the
#'   time of about five to seven evaluations whatever the number of items or
#'   persons, a few per cent of a fit. On a fit that was not refined
#'   (\code{refine = "none"}, or a 2PL at one dimension under
#'   \code{"auto"}) this curvature is the quadrature marginal's at the fitted
#'   modes rather than the Laplace objective's; the two agree near the
#'   optimum, and far from it a fit the exact route calls
#'   \code{"suboptimal"} may be called \code{"notmaximum"} here -- neither
#'   certifies it. Because this route can also find negative curvature the
#'   exact one does not, along a direction only a prior identifies, a
#'   \code{"notmaximum"} from negative curvature is re-tested by the exact
#'   route whenever that projects within
#'   \code{certifyEscalate} seconds; the exact
#'   verdict is then the one reported, and the fast one is kept in
#'   \code{laplaceStatus$certificate$fast}.
#'
#'   \code{"exact"}: the whole Hessian by central differences of the
#'   gradient, two evaluations per free parameter, which roughly doubles a
#'   small fit and is out of reach for large ones. Ask for it to have the
#'   fitted objective's own curvature, with the coupling between items kept,
#'   when a small fit's standard errors or an unrefined fit's verdict are what
#'   will be reported; \code{certifyBudget} caps its time.
#'   \code{FALSE} turns the certificate off: \code{converged} is then the
#'   optimiser's own verdict and the default standard errors the closed-form
#'   profile ones. Default \code{TRUE}.
#' @param jitter Numeric. Small jitter added to stabilise the person
#'   precision factorisations. Default is 1e-6.
#' @param corrParam Character. Parameterisation of the latent
#'   correlation when it is estimated. `"cpc"` (default): canonical partial
#'   correlations, each through tanh, the construction Stan's
#'   `cholesky_corr` uses (ctsem's `sdpcor2cov`); every correlation matrix is
#'   reached, and the first row's coordinates are Fisher's z of the
#'   correlations with dimension 1. `"normalized_chol"`: a unit-diagonal
#'   Cholesky factor, rows normalised. Both are bijections onto the
#'   correlation matrices, so the estimate does not depend on the choice,
#'   only the optimiser's path. (`"cpc"` was called `"stan_corsqrt"` until
#'   November 2026, a name that suggested ctsem's `corsqrt`, which is a
#'   different map and does not reach every matrix.)
#' @param refine Character. Laplace estimator only (for
#'   \code{"map"} it picks only how \code{logLik()}'s marginal likelihood is
#'   evaluated). Whether to finish a \code{"laplace"} fit on
#'   the marginal likelihood with each person's integral done by adaptive
#'   Gauss-Hermite quadrature, centred at the Laplace mode, instead of by the
#'   Laplace approximation. The refinement starts from the Laplace optimum and
#'   uses the same optimiser, so it is a short continuation, not a second fit.
#'   \code{"auto"} (default): with free asymptotes (3PL, 4PL), by quadrature
#'   at any dimension; without, not at all in one dimension, by quadrature in
#'   two and three, and by \code{"laplace2"} beyond three, where Laplace put
#'   2PL loadings 0.12 to 0.22 standard errors low on simulated data and
#'   quadrature costs about four times as much (earlier versions used
#'   \code{"laplace2"} from two dimensions on; see below for why that
#'   changed). \code{"agq"} always refines by quadrature: a product
#'   Gauss-Hermite rule up to three dimensions, and beyond that an expansion
#'   of each person's log integral in product rules on every pair (and,
#'   coarsely, every triple) of dimensions, which on 3PL data at nine
#'   dimensions, where Laplace was up to seven standard errors off, came
#'   within 0.5 of a 16,384-point reference at a twelfth of its cost, and on
#'   4PL data at five dimensions (Laplace 13 off) within 2 (quasi-Monte Carlo points instead,
#'   with \code{agqPoints}, need many thousands to be reliable: a 256-point
#'   refinement at nine dimensions was measured running away). \code{"laplace2"} refines by the
#'   second-order Laplace approximation, each person's Laplace value plus its
#'   leading correction from the third and fourth derivatives, which costs the
#'   same at any dimension; at nine dimensions with cross loadings it cut the
#'   per-person error of the log marginal from 0.095 to 0.004 nats, against
#'   0.012 for 256 quasi-Monte Carlo points. \code{"none"} never refines. Why: Laplace is biased when asymptotes are free.
#'   Measured on simulated 3PL data, the exact-marginal optimum sat about half
#'   a standard error above the Laplace one in every discrimination (loadings
#'   about 5 per cent larger), and on 4PL data nearly one standard error (8 to
#'   13 per cent); the bias is fixed per person while standard errors shrink
#'   with N, so intervals under-cover more as data grow. Laplace can also hold
#'   a fit at an optimum the exact marginal does not have. For the
#'   one-dimensional 2PL the shift was about 0.03 standard errors, which is
#'   why \code{"auto"} leaves it alone -- under the item priors. Without them (\code{priors = FALSE})
#'   the 2PL Laplace marginals reward a near-step curve for a weakly
#'   identified item: on sparse simulated data with 75 training responses per
#'   item, 75 per cent of one-dimensional Laplace fits had a discrimination
#'   above 10, against 10 per cent of the same fits finished by quadrature and
#'   5 per cent for an EM quadrature fit (paper/Submission2,
#'   unregularised_marginal_check.R). Set \code{"agq"} when the item priors
#'   are off. Without them an item can also run off along its own ray, its
#'   loading and intercept growing together towards a step, where the
#'   gradient along the ray vanishes. So the refinement judges each stretch
#'   of steps taken on held quadrature nodes against the objective with the
#'   nodes re-centred, and undoes one that lost more than re-centring alone
#'   moves it (held nodes are a discrete ability distribution, which a step
#'   between two of them fits better the steeper it is); and it restarts
#'   from run-off items pulled back along their rays, keeping whichever end
#'   is best on its own objective. \code{laplaceStatus$refine} records both
#'   (\code{held_nodes_lost}, \code{pulled_back}). The second-order finish
#'   also falls short, with the priors on,
#'   when each person has only a few responses per dimension. On sparse
#'   three-dimensional 2PL data with about eight fitted responses per person,
#'   its primary loadings had an RMSE of .283 against .235 for the same fits
#'   finished by quadrature, and sat higher (mean error +.045 against +.020),
#'   in every one of 20 replications; and with 1,350 persons, 2 to 4 per cent
#'   of its fits were certified at a spurious optimum with one item at a
#'   discrimination of 4 to 10, where quadrature put it at 1.6 and an EM fit
#'   below 2 (paper/Submission2, Study 2). That is why \code{"auto"} now
#'   finishes the 2PL by quadrature up to three dimensions, at four to five
#'   times the former cost there. At nine dimensions the same data showed
#'   the smaller, systematic part of the problem (curves recovered slightly
#'   less closely than by quadrature, no spurious optima in ten fits), and
#'   quadrature there costs about four times as much; set \code{"agq"} for
#'   sparse high-dimensional fits when accuracy matters more than speed.
#'   The reported \code{logLik} is then the quadrature marginal;
#'   \code{laplaceStatus} records both values and what the refinement did.
#' @param agqNodes,agqPoints Quadrature rule sizes for `refine`.
#'   \code{refine}. Up to three dimensions the product rule costs
#'   \code{agqNodes^K} likelihood passes per person, so the default falls with
#'   dimension: 9, 7 and 5 for one, two and three dimensions. Beyond three,
#'   the pairwise expansion costs about \code{K^2 agqNodes^2 / 2} nodes per
#'   person, default 7, plus a three-way correction at \code{agqNodes3} nodes
#'   per dimension, about 2,200 nodes in all at nine dimensions.
#'   uses this many quasi-Monte Carlo points per person instead of the
#'   pairwise expansion, in antithetic pairs, as importance sampling through
#'   the Laplace Gaussian. Held fixed during the fit they can be exploited
#'   unless there are many thousands. Default \code{NULL}.
#' @param keepCovariance Logical. Whether to keep each person's
#'   posterior covariance matrix (\code{fit$personPosterior$covariance}), which
#'   \code{\link{reliability}} and \code{\link{looIRT}} need. The precision is
#'   always kept. Covariances are otherwise retained only when the fit needs
#'   them (estimated correlations, empirical Bayes). Default is FALSE.
#' @param diagnostics Logical. Whether to store per-evaluation
#'   optimiser diagnostics in \code{fit$diagnostics}. Default is FALSE.
#' @param plot Logical. Whether to draw the optimiser diagnostic plot
#'   during fitting. Default is FALSE.
#' @param plotEvery Integer. Plot every N outer iterations when
#'   \code{plot=TRUE}. Default is 1.
#' @param ebayesMethod Character. How the prior
#'   hyperparameters are updated when \code{ebayes = TRUE}. \code{"laplace"} (default)
#'   approximates the integral over the item parameters and maximises the
#'   resulting profile marginal, which is bounded and needs no floor or
#'   multiplier. \code{"moment"} keeps the earlier variance-components rule,
#'   which is faster but relies on a floor.
#' @param ebayesIter Integer. Maximum empirical-Bayes rounds. Each round
#'   refits, updates the prior hyperparameters from the fit by the EM M-step
#'   for a normal-normal hierarchy, and stops early once every hyperparameter
#'   moves by less than a thousandth. Ignored when \code{ebayes = FALSE}.
#'   Default is 5.
#' @param ebayesCoarse Numeric. Tolerance multiplier for the intermediate
#'   empirical-Bayes refits. Those rounds exist only to
#'   produce estimates to update the hyperparameters from, so they are run at
#'   \code{tol * ebayesCoarse}; the final fit always uses
#'   \code{tol}. Default is 1000, so that with the default
#'   \code{tol} the rounds stop at 0.1 nats as before (the defaults
#'   were 100 and 1e-3 until September 2026).
#' @param ebayesMinSD Numeric. Floor on a prior SD estimated by
#'   \code{ebayesMethod = "moment"}. That rule subtracts a sampling-noise term
#'   and reaches zero whenever the data cannot support item-level variation, so
#'   the floor decides how hard those blocks pool. It does not apply to
#'   \code{"laplace"}, which is bounded by its own objective. Default is 0.05.
#' @param ebayesMultiplier Numeric. Multiplier on the prior SDs estimated by
#'   \code{ebayesMethod = "moment"}. Default is 2.
#' @param ebayesRefine Logical. Whether the intermediate empirical-Bayes fits
#'   are refined as the final one is (\code{refine}). Their estimates only
#'   feed the hyperparameter update, so \code{FALSE} saves time where the
#'   refinement barely moves the hyperparameters. Default \code{TRUE}.
#' @param metric Character. The metric that shapes the Fisher optimiser.
#'   \code{"auto"} (default) takes the dense Fisher information up to
#'   \code{metricDenseMax} free parameters and its block-diagonal part
#'   beyond: on small, densely linked designs the coupling between items
#'   carries real curvature, and at 2,000 items and more in sparse designs
#'   the dense assembly and factorisation cost more than they save.
#'   \code{"dense"} and \code{"blockdiag"} force one; \code{"none"} builds no
#'   metric, which hands the fit to the \code{"mize"} path.
#' @param metricDenseMax Integer. Free parameters up to which \code{"auto"}
#'   uses the dense metric. Default 1000.
#' @param metricMaxNnz Numeric. Largest dense metric, in entries, that will be
#'   built; beyond it the block-diagonal one is used, or none. Default 5e7.
#' @param corrMax Numeric. Bound on each partial correlation the optimiser
#'   holds the latent correlations within. In the flat tail of the
#'   correlation's transform the gradient is numerically zero and a fit that
#'   reaches it cannot return; inside .999 the derivative is still 2e-3.
#'   \code{fitIRT} warns when a correlation ends on the bound. Default .999.
#' @param corrMetric Character. How the metric's correlation block is formed:
#'   \code{"analytic"} (default), the observed information of the Gaussian
#'   measurement model, or \code{"fd"}, by differencing the gradient, for
#'   comparison.
#' @param agqNodes3 Integer. Nodes per dimension of the three-way correction
#'   in the pairwise quadrature expansion used beyond three dimensions; 0
#'   drops the correction. Default 3.
#' @param agqInflate Numeric. Scale factor for quasi-Monte Carlo points
#'   (\code{agqPoints}) about the Laplace Gaussian. Measured at nine
#'   dimensions, 1.15 gave the smallest error at 256, 1,024 and 4,096 points,
#'   and 1.5 was worse than none. Default 1.15.
#' @param laplace2Floor Numeric. Optional floor on the curvature in the
#'   second-order Laplace correction (\code{refine = "laplace2"}), with its
#'   own exact derivative. Default 0, no floor.
#' @param runawaySlope Numeric. The screen for items that have run off, in
#'   logits per ability SD: a loading steeper than this, or an intercept this
#'   many logits beyond every ability within four SDs. It sets the
#'   certificate's \code{"diverged"} verdict and where the quadrature
#'   refinement pulls such items back to. \code{Inf} turns the screen off.
#'   Default 20.
#' @param runawayProbeItems Integer. How many run-off items, the largest
#'   first, are probed by pulling them back along their rays; each probe
#'   costs a few evaluations. The rest are named without a probe. Default 10.
#' @param saturationFloor Numeric. The certificate's threshold for a
#'   transform gone flat: a parameter whose transform's derivative is below
#'   this is tested by pulling it back towards its live range. Default 1e-3.
#' @param certifyDenseMax Integer. Largest number of free parameters for
#'   which the certificate factorises the whole curvature densely. Default
#'   2000.
#' @param certifyEscalate Numeric. Seconds within which a fast-route
#'   \code{"notmaximum"} verdict from negative curvature is re-tested by the
#'   exact route (see \code{certify}); 0 never re-tests. Default 60.
#' @param certifyBudget Numeric. Seconds the exact route (\code{certify =
#'   "exact"}) may take: it is skipped, with a message, when one timed
#'   evaluation projects past it, and the optimiser's verdict stands.
#'   (Formerly a number given as \code{certify} itself.) Default \code{Inf}.
#' @return A list of class `bigIRT_control` holding the settings given.
#' @seealso [irtPriors()], [fitIRT()]
#' @examples
#' irtControl(refine = "none", keepCovariance = TRUE)
#' @export
irtControl <- function(optimizer = c("fisher", "mize"), maxIter = 500L, tol = 1e-4,
                       gradTol = 1e-4, tolScale = c("relative", "per_obs"), polish = NA,
                       personTol = 1e-6, certify = TRUE, jitter = 1e-6,
                       corrParam = c("cpc", "normalized_chol"),
                       refine = c("auto", "agq", "laplace2", "none"), agqNodes = NULL,
                       agqPoints = NULL, keepCovariance = FALSE, diagnostics = FALSE,
                       plot = FALSE, plotEvery = 1L,
                       ebayesMethod = c("laplace", "moment"), ebayesIter = 5L,
                       ebayesCoarse = 1000, ebayesMinSD = 0.05, ebayesMultiplier = 2,
                       ebayesRefine = TRUE,
                       metric = c("auto", "dense", "blockdiag", "none"),
                       metricDenseMax = 1000L, metricMaxNnz = 5e7,
                       corrMax = .999, corrMetric = c("analytic", "fd"),
                       agqNodes3 = 3L, agqInflate = 1.15, laplace2Floor = 0,
                       runawaySlope = 20, runawayProbeItems = 10L,
                       saturationFloor = 1e-3, certifyDenseMax = 2000L,
                       certifyEscalate = 60, certifyBudget = Inf){
  bigIRT_given_args(match.call(), environment(), "bigIRT_control")
}

#' Prior distributions for fitIRT
#'
#' Pass the result as `fitIRT(priors = )`; `priors = FALSE` fits without
#' priors, `priors = TRUE` (the default) uses the defaults shown. Only the
#' values given are recorded.
#'
#' Each item parameter has a normal prior on its unconstrained scale, whose
#' mean is itself estimated (see `fitIRT(estMeans = )`) with a normal
#' hyperprior: `*mean` is the hyperprior's centre and the prior's starting
#' mean, `*sd` the prior SD, `*meanSD` the hyperprior's SD.
#'
#' @param Amean,Asd,AmeanSD Loadings, on the raw scale the loading is the
#'   softplus of (`log(1 + exp(raw))`). Defaults .542 (a loading of 1), 1, 1.
#' @param Bmean,Bsd,BmeanSD Intercepts. Defaults 0, 2.5 and `Bsd`.
#' @param Cmean,Csd,CmeanSD Lower asymptotes, on the logit of `2 c` (so the
#'   lower asymptote is at most .5). Defaults 0, 1 and `Csd`.
#' @param Dmean,Dsd,DmeanSD Upper asymptotes, on the logit of `2 d - 1` (so
#'   the upper asymptote is at least .5). Defaults 0, 1 and `Dsd`.
#' @param abilityMean,abilitySD,abilityMeanSD The ability prior, per
#'   dimension (recycled to the number of dimensions): mean, SD, and the
#'   hyperprior SD of the mean when it is estimated. Defaults 0, 1, 1.
#' @param betaSD Prior SD of covariate coefficients (person and item).
#'   Default 10.
#'
#' @return A list of class `bigIRT_priors` holding the values given.
#' @seealso [], [fitIRT()]
#' @examples
#' irtPriors(Bsd = 1.5, abilitySD = c(1, 1.2))
#' @export
irtPriors <- function(Amean = .542, Asd = 1, AmeanSD = 1,
                      Bmean = 0, Bsd = 2.5, BmeanSD = NULL,
                      Cmean = 0, Csd = 1, CmeanSD = NULL,
                      Dmean = 0, Dsd = 1, DmeanSD = NULL,
                      abilityMean = 0, abilitySD = 1, abilityMeanSD = 1,
                      betaSD = 10){
  bigIRT_given_args(match.call(), environment(), "bigIRT_priors")
}

## The arguments a constructor call actually named, evaluated, as a classed
## list. Character choices are matched against their formals' choices here,
## so a misspelt value fails at the call that wrote it.
bigIRT_given_args <- function(call, env, cls){
  given <- setdiff(as.character(names(as.list(call))[-1]), "")
  fn <- sys.function(sys.parent())
  f <- formals(fn)
  out <- mget(given, envir = env)
  for(a in given){
    choices <- tryCatch(eval(f[[a]]), error = function(e) NULL)
    if(is.character(choices) && length(choices) > 1L && is.character(out[[a]]))
      out[[a]] <- match.arg(out[[a]], choices)
  }
  structure(out, class = c(cls, "list"))
}

## Defaults of a constructor, as the full list fitIRT() works from.
bigIRT_constructor_defaults <- function(fn){
  f <- formals(fn)
  out <- lapply(f, function(x) if(is.null(x)) NULL else eval(x))
  ## Choice vectors default to their first element.
  lapply(out, function(v) if(is.character(v) && length(v) > 1L) v[1L] else v)
}

## A control or priors value as fitIRT() takes it: a constructor result, or a
## plain list with the constructor's argument names, completed from defaults.
bigIRT_complete <- function(x, fn, what){
  if(is.null(x)) x <- list()
  ctor <- if(identical(what, "control")) "irtControl()" else "irtPriors()"
  if(!is.list(x)) stop("`", what, "` must come from ", ctor, " or be a list.", call. = FALSE)
  known <- names(formals(fn))
  bad <- setdiff(names(x), known)
  if(length(bad)) stop("unknown ", what, " setting", if(length(bad) > 1L) "s", ": ",
    paste(bad, collapse = ", "), ". Known: ", paste(known, collapse = ", "), call. = FALSE)
  if(!inherits(x, c("bigIRT_control", "bigIRT_priors")))
    x <- do.call(fn, x)                     # validates choices the same way
  full <- bigIRT_constructor_defaults(fn)
  full[names(x)] <- x
  full
}

## Settings that were options(bigIRT.*) until November 2026, and where each
## went. An option is session state: it changed a fit without appearing in
## its call, so a fit could not be reproduced from fit$call. A session that
## still sets one is stopped rather than ignored in silence.
bigIRT_removed_options <- c(
  bigIRT.laplace_metric = "irtControl(metric = )",
  bigIRT.dense_metric_max_par = "irtControl(metricDenseMax = )",
  bigIRT.fisher_max_nnz = "irtControl(metricMaxNnz = )",
  bigIRT.corr_max = "irtControl(corrMax = )",
  bigIRT.corr_metric = "irtControl(corrMetric = )",
  bigIRT.agq_nodes3 = "irtControl(agqNodes3 = )",
  bigIRT.agq_default_inflate = "irtControl(agqInflate = )",
  bigIRT.laplace2_floor = "irtControl(laplace2Floor = )",
  bigIRT.agq_eb_rounds = "irtControl(ebayesRefine = )",
  bigIRT.runaway_slope = "irtControl(runawaySlope = )",
  bigIRT.runaway_probe_items = "irtControl(runawayProbeItems = )",
  bigIRT.saturation_floor = "irtControl(saturationFloor = )",
  bigIRT.certify_dense_max = "irtControl(certifyDenseMax = )",
  bigIRT.certify_escalate = "irtControl(certifyEscalate = )",
  bigIRT.checkpoint_compress = "improveModel(checkpointCompress = )",
  bigIRT.dense_impl = "nothing (the R assembly is a test oracle, the solvers' impl argument)",
  bigIRT.blockdiag_impl = "nothing (the R assembly is a test oracle, the solvers' impl argument)",
  bigIRT.score_repeat_cov = "nothing (it was a comparison switch)")

bigIRT_check_options <- function(){
  set <- grep("^bigIRT\\.", names(options()), value = TRUE)
  if(!length(set)) return(invisible(NULL))
  where <- ifelse(set %in% names(bigIRT_removed_options), bigIRT_removed_options[set],
    "nothing (no longer exists)")
  stop("bigIRT no longer reads options(bigIRT.*), and this session sets ",
    if(length(set) > 1L) "these" else "this", ":\n",
    paste0("  ", set, ": now ", where, collapse = "\n"),
    "\nUnset with options(", set[1], " = NULL).", call. = FALSE)
}

## Where each former fitIRT() argument went, for the error that names it.
bigIRT_moved_args <- c(
  laplaceOptimizer = "control = irtControl(optimizer = )",
  laplaceOuterIter = "control = irtControl(maxIter = )",
  laplaceTol = "control = irtControl(tol = )",
  laplaceGradTol = "control = irtControl(gradTol = )",
  laplaceTolScale = "control = irtControl(tolScale = )",
  laplacePolish = "control = irtControl(polish = )",
  laplacePersonTol = "control = irtControl(personTol = )",
  laplaceCertify = "control = irtControl(certify = )",
  laplaceJitter = "control = irtControl(jitter = )",
  laplaceCorrParam = "control = irtControl(corrParam = )",
  laplaceRefine = "control = irtControl(refine = )",
  agqNodes = "control = irtControl(agqNodes = )",
  agqPoints = "control = irtControl(agqPoints = )",
  laplaceKeepCovariance = "control = irtControl(keepCovariance = )",
  laplaceDiagnostics = "control = irtControl(diagnostics = )",
  laplacePlot = "control = irtControl(plot = )",
  laplacePlotEvery = "control = irtControl(plotEvery = )",
  ebayesMethod = "control = irtControl(ebayesMethod = )",
  ebayesIter = "control = irtControl(ebayesIter = )",
  ebayesCoarse = "control = irtControl(ebayesCoarse = )",
  ebayesMinSD = "control = irtControl(ebayesMinSD = )",
  ebayesmultiplier = "control = irtControl(ebayesMultiplier = )",
  invspAMeandat = "priors = irtPriors(Amean = )",
  invspASD = "priors = irtPriors(Asd = )",
  AMeanSD = "priors = irtPriors(AmeanSD = )",
  BMeandat = "priors = irtPriors(Bmean = )",
  BSD = "priors = irtPriors(Bsd = )",
  BMeanSD = "priors = irtPriors(BmeanSD = )",
  logitCMeandat = "priors = irtPriors(Cmean = )",
  logitCSD = "priors = irtPriors(Csd = )",
  logitCMeanSD = "priors = irtPriors(CmeanSD = )",
  logitDMeandat = "priors = irtPriors(Dmean = )",
  logitDSD = "priors = irtPriors(Dsd = )",
  logitDMeanSD = "priors = irtPriors(DmeanSD = )",
  AbilityMeandat = "priors = irtPriors(abilityMean = )",
  AbilitySD = "priors = irtPriors(abilitySD = )",
  AbilityMeanSD = "priors = irtPriors(abilityMeanSD = )",
  betaScale = "priors = irtPriors(betaSD = )",
  normaliseScale = "normalise = list(scale = )",
  normaliseMean = "normalise = list(mean = )")
