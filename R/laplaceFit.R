## Fitting: the optimisation driver over the objective in R/laplaceBackend.R,
## with its Newton polish and its quadrature refinement.

## The objective as the optimisers see it. One evaluation per distinct point
## -- mize asks for fn and gr separately, and a metric build differences
## around a point -- with the person modes of the last point as the warm start
## of the next. Everything the stages of a fit share and change lives in the
## returned environment: `context`, which the quadrature refinement switches
## (the solver and every evaluation read it when called), the cached point,
## the warm start `theta_warm`, the evaluation `count` and the `history`.
## `get(par)` is the evaluation, `fg(par)` the form the L-BFGS takes,
## `solver(e)` the metric at an evaluation, `forget()` drops the cache.
bigIRT_laplace_evaluator <- function(state, sdat, prior_precision, context, layout,
  niter, jitter, person_tol, keep_covariance, verbose = 0L, trace_fn = NULL,
  collect_history = FALSE, plot_callback = NULL, plot_every = 1L){
  obj <- new.env(parent = emptyenv())
  obj$context <- context
  obj$count <- 0L
  obj$theta_warm <- state$AbilityBase
  obj$cache_par <- NULL
  obj$cache_eval <- NULL
  obj$history <- list()
  obj$last_value <- NULL
  obj$last_par <- NULL
  obj$last_theta <- NULL
  obj$forget <- function(){ obj$cache_par <- NULL; obj$cache_eval <- NULL }
  obj$get <- function(par){
    if(!is.null(obj$cache_par) && identical(as.numeric(par), obj$cache_par)) return(obj$cache_eval)
    t_eval <- as.numeric(proc.time()[["elapsed"]])
    obj$count <- obj$count + 1L
    res <- bigIRT_laplace_direct_objective(
      par = par,
      state = state,
      sdat = sdat,
      prior_precision = prior_precision,
      theta_init = obj$theta_warm,
      jitter = jitter,
      max_attempts = 8L,
      max_iter = max(20L, as.integer(niter * 2L)),
      tol = person_tol,
      keep_covariance = keep_covariance,
      context = obj$context
    )
    eval_sec <- as.numeric(proc.time()[["elapsed"]]) - t_eval
    # Keep the last solved modes as a warm start for a *new* candidate, but
    # never rerun a candidate merely because mize requests its fn/gr pair.
    obj$theta_warm <- res$posterior$theta_mode
    obj$cache_par <- as.numeric(par)
    obj$cache_eval <- res
    if(as.integer(verbose) >= 2L){
      tt <- res$timings
      trace_msg <- sprintf(
        paste0(
          "Direct Laplace eval %d: total=%.3fs | person=%.3fs | row=%.3fs | item=%.3fs | ",
          "post=%.3fs | setup=%.3fs | prior=%.3fs | item_grad=%.3fs | mean_grad=%.3fs | corr_grad=%.3fs | ",
          "obj=%.6f | grad=%.3g"
        ),
        obj$count,
        if(!is.null(tt$totalSec)) tt$totalSec else eval_sec,
        if(!is.null(tt$personKernelSec)) tt$personKernelSec else NA_real_,
        if(!is.null(tt$rowAssemblySec)) tt$rowAssemblySec else NA_real_,
        if(!is.null(tt$itemKernelSec)) tt$itemKernelSec else if(!is.null(tt$kernelSec)) tt$kernelSec else NA_real_,
        if(!is.null(tt$postKernelSec)) tt$postKernelSec else NA_real_,
        if(!is.null(tt$setupSec)) tt$setupSec else NA_real_,
        if(!is.null(tt$priorSec)) tt$priorSec else NA_real_,
        if(!is.null(tt$itemGradSec)) tt$itemGradSec else NA_real_,
        if(!is.null(tt$abilityMeanSec)) tt$abilityMeanSec else 0,
        if(!is.null(tt$corrGradSec)) tt$corrGradSec else 0,
        res$value,
        sqrt(sum(res$approx_grad^2))
      )
      if(is.function(trace_fn)) trace_fn(trace_msg) else message(trace_msg)
    }
    if(isTRUE(collect_history)){
      cur_theta <- res$posterior$theta_mode
      cov_arr <- res$posterior$covariance
      prec_arr <- res$posterior$precision
      ## From the covariance when it is kept, otherwise from the precision
      ## every evaluation solves for.
      post_sd <- if(!is.null(cov_arr)){
        ## Diagonals of a K x K x N array sit at a fixed stride; an lapply over
        ## persons to take them is a loop over the whole sample.
        Kc <- dim(cov_arr)[1]; Nc <- dim(cov_arr)[3]
        sel <- rep((seq_len(Kc) - 1L) * (Kc + 1L) + 1L, times = Nc) +
          rep((seq_len(Nc) - 1L) * Kc * Kc, each = Kc)
        sqrt(pmax(as.numeric(cov_arr)[sel], 0))
      } else if(!is.null(prec_arr) && length(dim(prec_arr)) == 3L){
        as.numeric(bigIRT_precision_sd(prec_arr))
      }
      if(!is.null(post_sd)){
        post_sd <- post_sd[is.finite(post_sd)]
        if(length(post_sd)){
          mean_post_sd <- mean(post_sd, na.rm = TRUE)
          max_post_sd <- max(post_sd, na.rm = TRUE)
        } else {
          mean_post_sd <- NA_real_
          max_post_sd <- NA_real_
        }
      } else {
        mean_post_sd <- NA_real_
        max_post_sd <- NA_real_
      }
      last_value <- obj$last_value; last_par <- obj$last_par; last_theta <- obj$last_theta
      obj$history[[length(obj$history) + 1L]] <- list(
        outerIter = obj$count,
        objective = res$value,
        relativeImprove = if(is.null(last_value) || !is.finite(last_value) || abs(last_value) < .Machine$double.eps) NA_real_ else abs((res$value - last_value) / last_value),
        itemStepRms = if(is.null(last_par)) NA_real_ else sqrt(mean((par - last_par)^2)),
        personStepRms = if(is.null(last_theta)) NA_real_ else sqrt(mean((as.numeric(cur_theta) - as.numeric(last_theta))^2)),
        itemGradNorm = sqrt(sum(res$approx_grad^2)),
        meanPosteriorSD = mean_post_sd,
        maxPosteriorSD = max_post_sd,
        personConverged = all(res$posterior$converged),
        itemStepSec = eval_sec,
        objectiveEvalSec = eval_sec,
        outerIterSec = eval_sec,
        personKernelSec = if(!is.null(res$timings$personKernelSec)) res$timings$personKernelSec else NA_real_,
        rowAssemblySec = if(!is.null(res$timings$rowAssemblySec)) res$timings$rowAssemblySec else NA_real_,
        itemKernelSec = if(!is.null(res$timings$itemKernelSec)) res$timings$itemKernelSec else NA_real_,
        kernelSec = if(!is.null(res$timings$kernelSec)) res$timings$kernelSec else NA_real_,
        setupSec = if(!is.null(res$timings$setupSec)) res$timings$setupSec else NA_real_,
        priorSec = if(!is.null(res$timings$priorSec)) res$timings$priorSec else NA_real_,
        itemGradSec = if(!is.null(res$timings$itemGradSec)) res$timings$itemGradSec else NA_real_,
        abilityMeanSec = if(!is.null(res$timings$abilityMeanSec)) res$timings$abilityMeanSec else NA_real_,
        corrGradSec = if(!is.null(res$timings$corrGradSec)) res$timings$corrGradSec else NA_real_,
        itemTargetEvals = obj$count,
        itemMaskedGradNorm = sqrt(sum(res$approx_grad^2)),
        personMeanNiter = mean(res$posterior$niter, na.rm = TRUE),
        personMaxNiter = max(res$posterior$niter, na.rm = TRUE)
      )
      obj$last_value <- res$value
      obj$last_par <- par
      obj$last_theta <- cur_theta
      if(!is.null(plot_callback) && (obj$count %% max(1L, as.integer(plot_every)) == 0L)){
        try(plot_callback(obj$history), silent = TRUE)
      }
    }
    obj$cache_eval
  }
  obj$fg <- function(par){
    r <- obj$get(par)
    list(f = -r$value, g = -r$approx_grad, ev = r, x = par)
  }
  gfun <- function(par) -obj$get(par)$approx_grad
  obj$solver <- function(e) bigIRT_laplace_metric_solver(e, sdat, obj$context, layout, gfun)
  obj
}

## Newton polish.
##
## L-BFGS gives up early on large problems: at 8 million responses it stops
## reporting progress with a Newton decrement of 300, and a single Newton step
## from that point recovers 146 units of objective against 149.5 predicted.
## The curvature needed is the per-item information the empirical-Bayes path
## already builds, so each step costs one closed-form assembly plus a short
## backtracking search. The item blocks carry essentially all of the remaining
## gradient, so only they are stepped. Up to `steps` steps from `par`, with
## the evaluator's context and warm start; returns the point reached, the
## steps taken and the gain.
bigIRT_laplace_polish <- function(obj, par, steps, polish_tol, state, sdat,
  prior_precision, layout, jitter, person_tol){
  out <- list(par = par, steps = 0L, gain = 0)
  for(sIt in seq_len(steps)){
    cur <- bigIRT_laplace_direct_objective(
      par = out$par, state = state, sdat = sdat, prior_precision = prior_precision,
      theta_init = obj$theta_warm, jitter = jitter, tol = person_tol,
      keep_covariance = TRUE, context = obj$context)
    stp <- try(bigIRT_laplace_newton_step(cur, sdat, obj$context, layout), silent = TRUE)
    if(inherits(stp, "try-error") || is.null(stp)) break
    predicted <- 0.5 * sum(cur$approx_grad * stp)
    if(!is.finite(predicted) || predicted <= polish_tol) break
    moved <- FALSE
    for(alpha in c(1, 0.5, 0.25, 0.1, 0.05)){
      cand <- out$par + alpha * stp
      ## Covariances must be retained here. With person covariates, an
      ## estimated ability mean or an estimated correlation, the gradient
      ## path needs them and throws without them -- which a tryCatch turns
      ## into a rejected step, so the polish silently does nothing on exactly
      ## the fits that need it most.
      v <- tryCatch(bigIRT_laplace_direct_objective(
        par = cand, state = state, sdat = sdat, prior_precision = prior_precision,
        theta_init = obj$theta_warm, jitter = jitter, tol = person_tol,
        keep_covariance = TRUE, context = obj$context)$value,
        error = function(e) -Inf)
      if(is.finite(v) && v > cur$value){
        out$par <- cand
        out$gain <- out$gain + (v - cur$value)
        out$steps <- out$steps + 1L
        moved <- TRUE
        break
      }
    }
    if(!moved) break
  }
  out
}

## Quadrature refinement. From the Laplace optimum, continue on the
## objective with the person integrals done by adaptive Gauss-Hermite
## quadrature (`refine`, rules from bigIRT_agq_rules), or by second-order
## Laplace, with the same optimiser and metric. Laplace is biased for free
## asymptotes and can hold a fit at an optimum the exact marginal does not
## have (src/agq_backend.cpp); starting where it ended makes the refinement a
## short run rather than a second fit. The convergence verdict is then the
## refinement's. Switches `obj$context` to the refined objective and returns
## `fit` moved to the refinement's end, with `fit$refine` describing it.
bigIRT_laplace_refine <- function(obj, fit, refine, sdat, layout, tol, niter, corr_bounds){
  lap_value <- obj$get(fit$par)$value
  lap_par <- fit$par
  lap_evals <- obj$count
  if(inherits(refine, "bigIRT_agq_rules")) obj$context$agq <- refine else {
    obj$context$laplace2 <- TRUE
    obj$context$laplace2_floor <- refine$floor %||% 0
  }
  ## Nodes are held where the Laplace posterior puts them and re-centred at
  ## each metric refresh, not at every evaluation. With the nodes fixed the
  ## objective is an ordinary smooth function whose Fisher-identity gradient
  ## is exact, and an evaluation skips the person mode solve -- about half
  ## its cost. Re-centring moves the value by the change in quadrature
  ## error, so the search takes the re-evaluated point from there, and the
  ## fit only stops once a re-centred point shows no gain left.
  held_nodes <- inherits(refine, "bigIRT_agq_rules")
  ## What the stages below share and change: whether the nodes are held now,
  ## the best re-centred point and what the stretch that ended the held nodes
  ## lost, the run-off items pulled back, and the counts reported.
  rs <- new.env(parent = emptyenv())
  rs$fixed_nodes <- held_nodes
  rs$best <- NULL
  rs$held_lost <- NA_real_
  rs$pulled <- NULL
  rs$rf_iter <- 0L; rs$rounds <- 0L; rs$restarts <- 0L
  recentre <- function(par){
    obj$context$agq_centre <- NULL
    obj$forget()
    e <- obj$fg(par)
    if(rs$fixed_nodes) obj$context$agq_centre <- e$ev$posterior
    e
  }
  ## Held nodes can be exploited. Away from where they were placed they are
  ## a fixed discrete ability distribution, and an item made a step between
  ## two of them fits that distribution better the steeper it is, without
  ## bound. Each such stretch of steps gains on the held nodes and loses on
  ## the objective, so a run of them walks the item out along its own ray,
  ## every re-centring a little lower than the last. A three-dimensional
  ## 2PL with priors = FALSE can take an item from a discrimination of 58 to
  ## 6197 that way and end 46 nats below where the refinement started.
  ## So each re-centred point is judged against `best`, the best re-centred
  ## point so far, and a stretch that ends lower by more than `slack` is
  ## undone: the fit goes back to `best` and on with nodes that move, where
  ## every evaluation is the objective itself and cannot be exploited this
  ## way. Re-centring also moves the value by the change in quadrature
  ## error, so near an optimum a stretch can end a little lower without
  ## anything being exploited: on regularised 2PL to 4PL fits in three
  ## dimensions by up to 6e-6 nats per person (in five, under 1e-4 nats in
  ## all at 3,000 persons), where the exploited stretches of seven
  ## unregularised benchmark fits lose from 2e-3 per person up.
  ## `slack` is 1e-4 per person, between the two; below it the fit goes on,
  ## `best` unchanged, and returns `best` if it ends lower (refine_from), so
  ## the end is never more than `tol` below the best point seen.
  slack <- max(tol, 1e-4 * as.numeric(sdat$Nsubs))
  judge <- function(ec){
    if(is.finite(ec$f) && ec$f <= rs$best$f + slack){
      if(ec$f < rs$best$f) rs$best <- ec
      return(TRUE)
    }
    rs$held_lost <- if(is.finite(ec$f)) ec$f - rs$best$f else Inf
    FALSE
  }
  ## An item that has run off (R/certify.R) is stuck rather than at an
  ## optimum wherever pulling it back along its own ray gains: the gradient
  ## along a step item's ray vanishes, so no optimiser walks one back, held
  ## nodes or not. The unregularised Laplace 2PL hands the refinement such
  ## items (a discrimination of 58 where the exact marginal's maximum is
  ## 3.3, on the case above), and with moving nodes the refinement stops
  ## at 52. So the refinement starts, and when it ends starts again, from
  ## the run-off items pulled back wherever that gains on its own objective.
  ## With `to` NULL each item goes to the best of the certificate's probe
  ## points short of the screen itself (half, a quarter and an eighth of
  ## it: an item put exactly on the screen is no longer screened, so a
  ## refinement that could not move it would leave it there unnamed, as in
  ## two of 80 unregularised 3D fits), in order of gain, one at a time while
  ## the value rises; with `to` a fraction of the screen, every run-off item
  ## goes there, gain or not (the retries below). NULL when nothing has run
  ## off and no evaluation was made; otherwise the re-centred evaluation at
  ## the point reached, the `items` moved (none when nothing gained) and the
  ## gain.
  pull_back <- function(e, to = NULL){
    ra <- tryCatch(bigIRT_runaway_items(e$ev$state, sdat, layout), error = function(err) NULL)
    if(!length(ra$item)) return(NULL)
    x <- e$x; moved <- integer(0)
    if(is.null(to)){
      value_at <- function(p) tryCatch(-recentre(p)$f, error = function(err) -Inf)
      pb <- bigIRT_runaway_pullback(value_at, e$x, ra, sdat, layout, -e$f,
        fractions = c(1/2, 1/4, 1/8))
      ord <- order(-pb$gain)
      ord <- ord[is.finite(pb$gain[ord]) & pb$gain[ord] > tol]
      v <- -e$f
      for(i in ord){
        p <- bigIRT_runaway_pull(x, ra[ra$item == pb$item[i], , drop = FALSE],
          pb$to[i] / pb$magnitude[i], sdat, layout)
        vp <- value_at(p)
        if(is.finite(vp) && vp > v + tol){ x <- p; v <- vp; moved <- c(moved, pb$item[i]) }
      }
    } else for(it in unique(ra$item)){
      r <- ra[ra$item == it, , drop = FALSE]
      f <- to * bigIRT_runaway_slope(sdat) / bigIRT_runaway_magnitude(r, sdat)
      if(is.finite(f) && f > 0 && f < 1){
        x <- bigIRT_runaway_pull(x, r, f, sdat, layout)
        moved <- c(moved, it)
      }
    }
    ec <- recentre(x)
    list(e = ec, items = moved, gain = e$f - ec$f)
  }
  note_pull <- function(pb, at, kept = TRUE)
    rs$pulled <- rbind(rs$pulled, data.frame(at = at, items = paste(pb$items, collapse = ","),
      gain = pb$gain, kept = kept, stringsAsFactors = FALSE))
  refresh_r <- function(e){
    m <- obj$solver(e)
    ec <- recentre(e$x)
    if(rs$fixed_nodes && !judge(ec)) return(list(stop = TRUE))
    list(minv = m, e = ec)
  }
  ## The refinement from `x`: rounds of held nodes, each judged, then
  ## moving nodes if a stretch lost; and from an end with run-off items
  ## that gain when pulled back (at most three times), again from there.
  ## `start`, when given, is x re-centred already, the nodes held there if
  ## they are to be. Returns the end's re-centred evaluation and the last
  ## search.
  refine_from <- function(x, start = NULL){
    rs$fixed_nodes <- held_nodes
    if(is.null(start)) start <- recentre(x)
    rs$best <- start
    x_r <- start$x
    m_r <- obj$solver(start)
    obj$get(x_r)
    nround <- 0L; nrestart <- 0L
    repeat {
      rs$rounds <- rs$rounds + 1L; nround <- nround + 1L
      rf <- bigIRT_laplace_lbfgs(x_r, obj$fg, minv = m_r, maxit = as.integer(niter),
        gain_tol = tol, refresh = refresh_r,
        refresh_every = 10L, bounds = corr_bounds)
      rs$rf_iter <- rs$rf_iter + rf$iter
      x_r <- rf$par
      more <- FALSE
      if(rs$fixed_nodes){
        ## The round's end, re-centred and judged; a round a refresh
        ## stopped was judged there.
        e_c <- if(!identical(rf$terminate$what, "refresh_stop")) recentre(x_r)
        if(is.null(e_c) || !judge(e_c)){
          rs$fixed_nodes <- FALSE
          rs$best <- recentre(rs$best$x)
          x_r <- rs$best$x
          m_r <- obj$solver(rs$best)
          obj$get(x_r)
          next
        }
        ## Converged on these nodes: go on, re-centred, only if that left
        ## something to gain.
        more <- rf$iter > 0L && nround < 5L && rf$terminate$what %in% c("gain", "noise_floor")
      } else {
        e_c <- obj$fg(x_r)
        if(e_c$f < rs$best$f) rs$best <- e_c
      }
      if(!more){
        pb <- if(nrestart < 3L) pull_back(e_c)
        if(!is.null(pb) && length(pb$items) && pb$e$f < rs$best$f - tol){
          nrestart <- nrestart + 1L; rs$restarts <- rs$restarts + 1L
          note_pull(pb, "end")
          rs$best <- pb$e
          x_r <- rs$best$x
          m_r <- obj$solver(rs$best)
          obj$get(x_r)
          next
        }
        break
      }
      m_r <- obj$solver(e_c)
      obj$get(x_r)
    }
    ## A held-node stretch that lost less than `slack` can leave the end
    ## below the best point; the best point is then the result.
    if(rs$best$f < e_c$f - tol){
      e_c <- rs$best
      rf$par <- rs$best$x
    }
    rf$f <- e_c$f
    list(e = e_c, rf = rf, metric = attr(m_r, "metric"))
  }
  e_r <- recentre(fit$par)
  ## pb$e is re-centred wherever the probes left it, and is the start
  ## whether or not anything moved.
  pb <- pull_back(e_r)
  if(!is.null(pb) && length(pb$items)) note_pull(pb, "start")
  start <- if(is.null(pb)) e_r else pb$e
  res <- refine_from(start$x, start)
  ## Pulling back only where it gains is not enough. A run-off item's
  ## neighbours adapt to it, so at the end of the case above pulling item
  ## 12 back alone loses 1.4 nats -- and yet the objective has an optimum 20
  ## nats higher with no item run off, which the refinement reaches from
  ## every run-off item pulled to a quarter of the screen together, a pull
  ## that first costs 23. So while the best end so far has run-off items,
  ## they are all pulled to a quarter, an eighth and a half of the screen
  ## (5, 2.5 and 10 logits per SD by default) in turn and the refinement
  ## rerun; the best end is kept, and the retries stop at one that gained
  ## and left nothing run off. Every end is a refinement's own, so the
  ## result is never worse than not having tried.
  for(to in c(1/4, 1/8, 1/2)){
    pb <- pull_back(res$e, to = to)
    if(is.null(pb) || !length(pb$items)) break
    alt <- refine_from(pb$e$x)
    kept <- alt$e$f < res$e$f - tol
    note_pull(pb, sprintf("retry at %g", to * bigIRT_runaway_slope(sdat)), kept = kept)
    if(kept){
      res <- alt
      ra <- tryCatch(bigIRT_runaway_items(res$e$ev$state, sdat, layout), error = function(err) NULL)
      if(!length(ra$item)) break
    }
  }
  rf <- res$rf
  rf$iter <- rs$rf_iter
  ## What is reported is the objective with the nodes centred at the end
  ## point itself, whatever round the loop stopped in: the final evaluation
  ## re-centres.
  obj$context$agq_centre <- NULL
  fit$refine <- list(approx = if(inherits(refine, "bigIRT_agq_rules")) "agq" else "laplace2",
    nodes = paste(refine$desc, collapse = ","),
    rule = list(nodes = refine$nodes, points = refine$points, inflate = refine$inflate,
      pairs = isTRUE(refine$pairs), nodes3 = refine$nodes3),
    iter = rf$iter, evals = obj$count - lap_evals, terminate = rf$terminate,
    rounds = rs$rounds, fixed_nodes = held_nodes,
    ## NA, or what the stretch of held-node steps that ended them lost on
    ## the re-centred objective (Inf: it was not finite there).
    held_nodes_lost = rs$held_lost,
    ## Run-off items pulled back, by index, with what the pull itself
    ## gained: at the start, at each end that restarted the refinement
    ## (`restarts`), and each retry, `kept` when its end was the better.
    ## NULL when none was.
    pulled_back = rs$pulled, restarts = rs$restarts,
    laplace_value = lap_value, agq_start = -e_r$f, agq_end = -rf$f,
    metric = res$metric, laplace_iter = fit$iter,
    laplace_terminate = fit$terminate)
  fit$par <- rf$par
  fit$iter <- rf$iter
  fit$terminate <- rf$terminate
  ## Guard. A legitimate refinement moves the objective by a few nats (17
  ## on a 20,000-person 3PL); an approximation the optimiser has learned to
  ## exploit moves it without bound (a second-order Laplace refinement of a
  ## two-dimensional 3PL goes to 1e13). Past half a nat per person, go back
  ## to the Laplace optimum rather than report the exploited point.
  ##
  ## A loss is another matter. Each stretch above is judged against the best
  ## re-centred point and only moves that gain are taken, so the end cannot
  ## be more than `tol` below the start, and the half-a-nat-per-person
  ## allowance a gain needs has no counterpart for a loss: a refinement
  ## that ends lower on its own objective has not followed it, and nothing
  ## it reached can be trusted.
  gain_r <- -rf$f - (-e_r$f)
  if(!is.finite(gain_r) || gain_r < -tol || gain_r > max(50, 0.5 * as.numeric(sdat$Nsubs))){
    warning(sprintf(paste0(if(isTRUE(gain_r < 0))
        "The %s refinement ended %.3g nats lower on its own objective than it started, which a descent cannot do; " else
        "The %s refinement moved the objective by %.3g nats, which no approximation error of this size can explain; ",
      "the fit reverts to the Laplace optimum. ",
      if(identical(fit$refine$approx, "laplace2"))
        "Second-order Laplace is not reliable with free asymptotes; control = irtControl(refine = \"agq\") is." else
        "Refit with more quadrature points (agqNodes, agqPoints), or control = irtControl(refine = \"none\")."),
      fit$refine$approx, if(isTRUE(gain_r < 0)) -gain_r else gain_r), call. = FALSE)
    obj$context$agq <- NULL; obj$context$laplace2 <- FALSE; obj$context$agq_centre <- NULL
    obj$forget()
    e_l <- obj$fg(lap_par)
    rl <- bigIRT_laplace_lbfgs(lap_par, obj$fg, minv = obj$solver(e_l), maxit = as.integer(niter),
      gain_tol = tol, refresh = function(e){ m <- obj$solver(e); obj$get(e$x); m },
      refresh_every = 10L, bounds = corr_bounds)
    fit$refine$rejected_par <- rf$par   # where the refinement went, for diagnosis
    fit$par <- rl$par; fit$iter <- rl$iter; fit$terminate <- rl$terminate
    fit$refine$reverted <- TRUE
  }
  fit
}

## Optimise the fitted objective over the item-side parameters, the person
## modes solved inside each evaluation. `objective` is "laplace" (the marginal,
## refined afterwards when `refine` is given) or "map" (the joint mode,
## R/mapBackend.R, which has no marginal to refine).
bigIRT_laplace_optimize_direct <- function(state, sdat, prior_precision,
  niter = 50L, tol = 1e-4, jitter = 1e-6, person_tol = 1e-6,
  keep_covariance = FALSE, cores = 1L, estimateAbilityCorr = FALSE,
  corr_paramization = c("normalized_chol", "cpc"),
  collect_history = FALSE, plot_callback = NULL, plot_every = 1L,
  verbose = 0L, trace_fn = NULL, polish_steps = NA_integer_,
  polish_tol = 1e-8, optimizer = c("fisher", "mize"), refine = NULL,
  certify = NULL, objective = c("laplace", "map"), metric = NULL, corr_max = .999){
  corr_paramization <- match.arg(corr_paramization)
  optimizer <- match.arg(optimizer)
  objective <- match.arg(objective)
  ## The joint-MAP objective has no correlation coordinate (see the note at
  ## the end of R/mapBackend.R) and no marginal to refine.
  if(identical(objective, "map")){ estimateAbilityCorr <- FALSE; refine <- NULL }
  built <- bigIRT_laplace_context(sdat, state, estimateAbilityCorr = estimateAbilityCorr,
    corr_paramization = corr_paramization, cores = cores, map = identical(objective, "map"),
    cache = TRUE)
  context <- built$context; state <- built$state; direct_layout <- built$layout
  ## irtControl's metric settings (type, size limits, correlation block),
  ## which the solvers read from the context.
  context$metric <- metric
  ## The latent correlations stay inside +-corr_max (bigIRT_laplace_corr_bounds).
  corr_bounds <- bigIRT_laplace_corr_bounds(direct_layout, corr_paramization, rmax = corr_max)
  init <- bigIRT_laplace_pack_direct_state(state, sdat, layout = direct_layout)
  if(length(init) == 0L){
    eval0 <- bigIRT_laplace_direct_objective(
      par = init, state = state, sdat = sdat, prior_precision = prior_precision,
      theta_init = state$AbilityBase, jitter = jitter, max_iter = max(20L, as.integer(niter)),
      tol = person_tol, keep_covariance = keep_covariance, context = context
    )
    return(list(state = eval0$state, optim = list(par = init, value = eval0$value, masked_grad_norm = 0, target_evals = 1L, iter = 0L, terminate = list(what = "no_free_item_parameters", val = NA_real_)), eval = eval0))
  }

  obj <- bigIRT_laplace_evaluator(state, sdat, prior_precision, context, direct_layout,
    niter = niter, jitter = jitter, person_tol = person_tol,
    keep_covariance = keep_covariance, verbose = verbose, trace_fn = trace_fn,
    collect_history = collect_history, plot_callback = plot_callback,
    plot_every = plot_every)
  minv <- NULL
  if(identical(optimizer, "fisher")){
    minv <- obj$solver(obj$fg(init))
    ## Finite-difference columns move the cache and the warm start; put both
    ## back at the point the optimiser is about to use.
    obj$get(init)
    ## No metric -- the information would be too dense to hold, or could not
    ## be factored -- means no reliable predicted gain either, so run the mize
    ## path with its polish rather than an unshaped L-BFGS that would stop on
    ## a number it cannot estimate.
    if(is.null(minv)){
      optimizer <- "mize"
      if(as.integer(verbose) >= 1L) message("Laplace: Fisher metric unavailable; using the mize optimiser.")
    }
  }
  if(identical(optimizer, "fisher") && !is.null(minv)){
    ## L-BFGS shaped by the person-coupled Fisher information; see
    ## R/laplaceOptimizer.R. `tol` is the predicted gain, in nats, below which
    ## it stops.
    refresh <- function(e){ m <- obj$solver(e); obj$get(e$x); m }
    ## When quadrature refinement follows, polishing the Laplace optimum is
    ## wasted: the refinement's target sits several nats of predicted gain
    ## away from it on 3PL and 4PL data. So the Laplace stage stops early.
    lap_tol <- if(!is.null(refine)) max(tol, 0.1) else tol
    fit <- bigIRT_laplace_lbfgs(init, obj$fg, minv = minv, maxit = as.integer(niter),
      gain_tol = lap_tol, refresh = refresh,
      refresh_every = 10L, bounds = corr_bounds)
    fit$metric <- attr(minv, "metric")
  } else {
    target_fg <- function(par){
      res <- obj$get(par)
      list(fn = -res$value, gr = -res$approx_grad)
    }
    fit <- mize::mize(
      init,
      fg = list(fg = target_fg, fn = function(par) target_fg(par)$fn,
        gr = function(par) target_fg(par)$gr),
      max_iter = niter,
      method = "L-BFGS",
      memory = 30,
      line_search = "Schmidt",
      step0 = "schmidt",
      ls_max_fn = 20L,
      abs_tol = tol,
      grad_tol = tol,
      rel_tol = 0,
      step_tol = 0,
      ginf_tol = 0
    )
  }
  ## The polish is a block-diagonal Newton step, the item-diagonal part of the
  ## curvature the Fisher-shaped optimiser already uses; after it there is
  ## nothing for the polish to find, so it runs after mize only. `NA` (the
  ## default) defers to that: 8 steps under mize, none under fisher -- the
  ## same resolved `optimizer`, so a fisher run that fell back from an
  ## unavailable metric (above) still gets the mize default. An explicit
  ## nonzero count under fisher would silently do nothing, which is worse
  ## than refusing it by name.
  resolved_polish_steps <- if(is.na(polish_steps)){
    if(identical(optimizer, "fisher")) 0L else 8L
  } else if(identical(optimizer, "fisher") && as.integer(polish_steps) != 0L){
    stop("irtControl(polish) has no effect under optimizer = \"fisher\": the ",
      "block-Newton polish only runs after the \"mize\" optimizer. Leave ",
      "polish at its default (NA), pass 0, or set irtControl(optimizer = \"mize\").",
      call. = FALSE)
  } else as.integer(polish_steps)
  fit$polish <- list(steps = 0L, gain = 0)
  if(resolved_polish_steps > 0L && !identical(optimizer, "fisher")){
    pol <- bigIRT_laplace_polish(obj, fit$par, resolved_polish_steps, polish_tol,
      state = state, sdat = sdat, prior_precision = prior_precision,
      layout = direct_layout, jitter = jitter, person_tol = person_tol)
    fit$par <- pol$par
    fit$polish <- list(steps = pol$steps, gain = pol$gain)
  }

  if(!is.null(refine))
    fit <- bigIRT_laplace_refine(obj, fit, refine, sdat, direct_layout,
      tol = tol, niter = niter, corr_bounds = corr_bounds)

  ## The final evaluation is fresh, with the clipping counters reset, so they
  ## describe the fitted point rather than every trial point the line search
  ## visited: counted along the path, whether a fit "clipped a lot" would
  ## depend on the optimiser that got there.
  bigIRT_laplace_clip_counts(reset = TRUE)
  obj$forget()
  final <- obj$get(fit$par)
  fit$clip_final <- bigIRT_laplace_clip_counts(reset = FALSE)
  fit$masked_grad_norm <- sqrt(sum(final$approx_grad^2))
  ## Keep the vector, not only its norm.  A single scaled norm cannot say which
  ## block failed to settle, and that is exactly the question asked whenever a
  ## fit stops short; it is one double per free item parameter.
  fit$grad <- final$approx_grad
  fit$layout <- direct_layout
  fit$target_evals <- obj$count
  fit$logLik <- final$value
  fit$timings <- final$timings
  ## The curvature certificate (R/certify.R), on the objective the fit ended
  ## on and at the point it ended at. `certify` is list(budget, tolerance), or
  ## NULL on the empirical-Bayes rounds, whose estimates are thrown away. After
  ## the fitted point's clip count is taken and outside the evaluator, so
  ## neither that count nor the optimiser's warm start sees its evaluations.
  if(!is.null(certify))
    fit$certificate <- tryCatch(bigIRT_certify(final = final, par = fit$par,
      context = obj$context, state = state, sdat = sdat, prior_precision = prior_precision,
      layout = direct_layout, jitter = jitter, route = certify$route %||% "fast",
      budget = certify$budget %||% Inf, tolerance = certify$tolerance,
      floor = certify$floor %||% 1e-3, dense_max = certify$dense_max %||% 2000,
      escalate = certify$escalate %||% 60,
      item_labels = certify$item_labels, scale_labels = certify$scale_labels),
      error = function(e) list(status = "unknown", certified = FALSE, converged = NA,
        reason = paste0("the certificate could not be computed: ", conditionMessage(e))))
  ## Items that have run off (R/certify.R), screened whether or not the
  ## certificate ran: one pass over the items, no evaluations.
  fit$runaway <- tryCatch(bigIRT_runaway_items(final$state, sdat, direct_layout),
    error = function(e) NULL)
  history <- obj$history
  if(length(history)){
    history[[length(history)]][["optimizerIter"]] <- if(!is.null(fit$iter)) fit$iter else NA_integer_
    history[[length(history)]][["optimizerTerminate"]] <- if(!is.null(fit$terminate$what)) as.character(fit$terminate$what) else NA_character_
    history[[length(history)]][["optimizerTerminateValue"]] <- if(!is.null(fit$terminate$val)) fit$terminate$val else NA_real_
  }
  ## The row context goes back too: it is data, not estimates, and the
  ## empirical-Bayes rounds and the output need the same one.
  list(state = final$state, optim = fit, eval = final, history = history,
    row_context = obj$context$row_context)
}
