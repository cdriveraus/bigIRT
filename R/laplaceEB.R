## Empirical-Bayes updates of the item prior hyperparameters between fits.

## Empirical Bayes hyperparameter update, for either estimator.
##
## This replaced, rather than ported, the rule the Stan joint-MAP path used
## (withdrawn in 0.2.0), whose logic had three
## problems. It set each prior SD to sd(estimates) * ebayesmultiplier, but the
## spread of estimates is the spread of the truth plus estimation noise, so that
## overstates the dispersion; the default multiplier of 2 then inflates the
## variance fourfold, which is the wrong direction for something whose purpose
## is regularisation. It trimmed with boxplot.stats()$out first, which pulls the
## SD back down by an amount nobody controls, so two ad hoc corrections fight
## each other. And it ran once rather than to a fixed point.
##
## The update here is the EM M-step for a normal-normal hierarchy. Item
## parameters are treated as theta_j ~ N(mu, tau^2) with the fit returning
## posterior modes, so
##
##   tau^2_new = mean( (theta_j - mu)^2 + Var(theta_j | data) )
##
## with Var(theta_j | data) = 1 / (I_j + 1/tau^2_old). The information I_j is
## accumulated per item from the response rows: for difficulty it is the same
## s^2/r weight the Hessian uses, and the asymptotes and discrimination carry
## their chain-rule factors. Adding the posterior variance is what the ability
## correlation M-step already did, and for the same reason: modes alone
## understate the second moment.
##
## Note what this does when a parameter is unidentified. I_j is then near zero,
## Var(theta_j | data) tends to tau^2_old, and the estimates sit at mu, so the
## update returns roughly what it started with. That is the correct answer
## given no information -- it is not a way of rescuing a prior that started in
## the wrong place.
bigIRT_laplace_eb_update <- function(state, sdat, context, row_effective, row_context,
                                     thetaBase, multiplier = 1, min_sd = 0.05){
  eta <- as.numeric(row_effective$eta_row)
  cr <- as.numeric(row_effective$c_row)
  dr <- as.numeric(row_effective$d_row)
  gg <- inv_logit(eta)
  qq <- gg * (1 - gg)
  u <- dr - cr
  p <- pmin(pmax(cr + u * gg, 1e-12), 1 - 1e-12)
  s <- u * qq
  r <- pmax(p * (1 - p), 1e-12)
  ## Fisher information, and deliberately so. This is information about an
  ## ITEM parameter, feeding Var(theta_j|data) = 1/(I_j + 1/tau^2) in an
  ## empirical-Bayes hyperparameter update -- a different object from the
  ## person-level Laplace curvature, which is the observed Hessian. Its
  ## guaranteed positivity is what keeps that reciprocal well behaved, and
  ## the shrinkage it produces is a prior the model states rather than an
  ## artefact of an approximation. Do not "correct" it to match the Laplace
  ## curvature.
  w <- s^2 / r                       # information in eta

  sum_by <- function(x, ref, n){
    ref <- as.integer(ref)
    keep <- ref > 0L
    if(!any(keep)) return(rep(0, n))
    agg <- rowsum(x[keep], ref[keep])
    out <- numeric(n)
    out[as.integer(rownames(agg))] <- as.numeric(agg)
    out
  }
  ## tau^2 = mean((est-mu)^2) - mean(1/I_j), floored at min_sd.
  ##
  ## This is deliberately the conservative estimator rather than the textbook
  ## one, and it is worth being explicit about why.
  ##
  ## The EM M-step for a normal-normal hierarchy is
  ## mean((est-mu)^2 + Var(theta_j|data)), adding the posterior variance back
  ## because posterior modes are shrunk. That is the right algebra when the
  ## estimates really are posterior means of a correctly specified hierarchy.
  ## Here they are joint MAP estimates from a fit in which the 3PL/4PL
  ## asymptotes are barely identified, the assumption fails, and the update
  ## walks upward: a loose prior lets the estimates spread, the spread feeds
  ## back as a looser prior. Measured on a 4PL with 20 responses an item, the
  ## discrimination SD went 1.0 -> 1.37 -> 1.72 -> 2.03 -> 2.26 -> 2.48 against
  ## a true spread of 0.33, and capping per-round growth at 1.5 only slowed it.
  ##
  ## Subtracting the sampling variance instead cannot inflate. Its cost is that
  ## it double-counts shrinkage and floors when the data cannot support
  ## item-level variation -- which on these designs is the honest reading:
  ## mean(1/I) for a per-item asymptote runs about fifteen times its true
  ## variance, and the fitted asymptotes correlate with the truth at about .07.
  ## Flooring pools the items towards a common asymptote, and pooling is what
  ## recovers difficulty on those cells. Erring towards too much pooling costs
  ## a little bias; erring the other way produced difficulty RMSE above 3.
  em_sd <- function(est, info, tau_old){
    est <- as.numeric(est)
    if(length(est) < 3L || !all(is.finite(est))) return(NULL)
    mu <- mean(est)
    noise <- mean(1 / pmax(info, 1e-8))
    tau2 <- mean((est - mu)^2) - noise
    list(mean = mu, sd = max(sqrt(max(tau2, 0)) * multiplier, min_sd))
  }
  out <- list(sdat = sdat, changed = character(0))
  set_block <- function(sd_name, mean_name, est, info, fixed_mean){
    tau_old <- as.numeric(out$sdat[[sd_name]])[1]
    upd <- em_sd(est, info, tau_old)
    if(is.null(upd)) return(invisible(NULL))
    out$sdat[[sd_name]] <<- upd$sd
    if(identical(as.integer(fixed_mean), 0L) && !is.null(mean_name))
      out$sdat[[mean_name]] <<- upd$mean
    out$changed <<- c(out$changed, sd_name)
  }

  ## The refs are free-parameter indices, so each information vector has one
  ## entry per FREE parameter, aligned with the estimates. It used to be sized
  ## at Nitems: with f parameters of a block fixed (anchors through itemDat,
  ## fixed loadings) its last f entries stayed zero, entered
  ## mean(1 / pmax(info, 1e-8)) at 1e8 each, and the prior SD floored at
  ## min_sd whatever the data said. With nothing fixed the two lengths agree,
  ## which is why it never showed.
  if(length(state$Bpars) >= 3L)
    set_block("BSDx", "BMeandat", state$Bpars,
      sum_by(w, context$B_ref, length(state$Bpars)), sdat$fixedBMean)

  ## Free-parameter length is the reliable signal: a 2PL leaves logitCpars
  ## empty rather than recording a model order in standata.
  if(length(state$logitCpars) >= 3L){
    ic <- sum_by(((1 - gg) * bigIRT_dc_dx(cr))^2 / r, context$C_ref, length(state$logitCpars))
    set_block("logitCSD", "logitCMeandat", state$logitCpars, ic, sdat$fixedCMean)
  }
  if(length(state$logitDpars) >= 3L){
    id <- sum_by((gg * bigIRT_dd_dx(dr))^2 / r, context$D_ref, length(state$logitDpars))
    set_block("logitDSD", "logitDMeandat", state$logitDpars, id, sdat$fixedDMean)
  }
  ## Discrimination enters through a*theta, so its information carries theta^2
  ## and the softplus derivative. Only the unidimensional case is handled; with
  ## several scales the mapping from rows to per-scale loadings is not a single
  ## index and the prior is left alone rather than updated approximately.
  ## Signed loadings (signedLoadings) are left out: their prior is centred at
  ## zero, so they are not draws from the population this block describes.
  signedA <- bigIRT_laplace_signed_A(sdat) == 1L
  if(as.integer(sdat$Nscales) == 1L && sum(!signedA) >= 3L){
    ## The row ability, covariate term included: that is what A multiplies.
    th <- as.numeric(bigIRT_row_ability(state, sdat, row_context, thetaBase, row_effective))
    dsp <- inv_logit(as.numeric(state$invspApars))
    if(any(signedA)) dsp[signedA] <- 1
    aref <- as.integer(context$A_ref[, 1])
    dspr <- rep(1, length(th)); keep <- aref > 0L
    dspr[keep] <- dsp[aref[keep]]
    ia <- sum_by(w * (th * dspr)^2, aref, length(state$invspApars))
    if(any(signedA))
      set_block("invspASD", "invspAMeandat", state$invspApars[!signedA], ia[which(!signedA)], sdat$fixedAMean)
    else
      set_block("invspASD", "invspAMeandat", state$invspApars, ia, sdat$fixedAMean)
  }
  out
}

## Prior hyperparameters by Laplace approximation over the item parameters.
##
## The moment rule in bigIRT_laplace_eb_update has no Occam term, so it either
## walks upward or floors depending on which way you write it. Approximating
## the integral over the item block instead gives a real objective in tau:
##
##   log L(tau) ~ sum_b [ -sum_j (psi_jb - mu_b)^2 / (2 tau_b^2) - n log tau_b ]
##                - 0.5 * log|H(tau)|
##
## and the -n log tau term is what keeps it bounded.
##
## Structure makes this cheap. A response belongs to exactly one item, so the
## item block of the joint Hessian is block diagonal by item; items couple only
## through the persons, via the Schur correction. Writing v for dp/dpsi, s for
## dp/deta and Sigma for the person posterior covariance, the correction
## collapses to a per-response scalar and the whole block is
##
##   S_j[b1,b2] = sum_{r in j} v_b1 v_b2 ( 1/r - s^2 (a' Sigma a) / r^2 )
##
## with a' Sigma a already computed for the gradients. Only the prior precision
## on the diagonal depends on tau, so S_j is built once per fit and the
## optimisation over tau costs one small determinant per item per evaluation.
##
## The discarded off-diagonal -- item i to item j through shared persons -- was
## implemented and measured. On 80 items at both 150 and 600 responses an item
## it changed difficulty RMSE in the fourth decimal (.3763 against .3764) for
## about 35 per cent more time, so it is not built here.
bigIRT_laplace_hyper_pieces <- function(state, sdat, context, row_effective,
                                        row_context, posterior, thetaBase){
  if(is.null(posterior$covariance))
    stop("Laplace hyperparameter estimation needs posterior covariances; set keep_covariance.")
  K <- as.integer(sdat$Nscales); ni <- as.integer(sdat$Nitems)
  ids <- as.integer(row_context$ids)
  eta <- as.numeric(row_effective$eta_row)
  cr <- as.numeric(row_effective$c_row); dr <- as.numeric(row_effective$d_row)
  gg <- inv_logit(eta); qq <- gg * (1 - gg); u <- dr - cr
  p <- pmin(pmax(cr + u * gg, 1e-12), 1 - 1e-12)
  s <- u * qq; r <- pmax(p * (1 - p), 1e-12)
  lo <- row_effective$loadings
  if(is.null(dim(lo))) lo <- matrix(lo, ncol = K)
  Sig <- posterior$covariance
  aSa <- numeric(length(ids))
  for(k in seq_len(K)) for(l in seq_len(K))
    aSa <- aSa + lo[, k] * lo[, l] * Sig[k, l, ids]
  wcorr <- 1 / r - (s^2 * aSa) / r^2      # profile weight after removing theta

  sig <- inv_logit(as.numeric(state$invspApars))
  ## Signed loadings (signedLoadings): slope one, and left out of the
  ## discrimination update, since their prior is centred at zero rather than
  ## drawn from the population this block describes.
  signedA <- bigIRT_laplace_signed_A(sdat) == 1L
  if(any(signedA)) sig[signedA] <- 1
  aref <- as.integer(context$A_ref[, 1])
  sigr <- rep(1, length(ids)); keep <- aref > 0L; sigr[keep] <- sig[aref[keep]]
  th1 <- bigIRT_row_ability(state, sdat, row_context, thetaBase, row_effective)[, 1]
  V <- list(B = -s, A = s * th1 * sigr,
            C = (1 - gg) * bigIRT_dc_dx(cr), D = gg * bigIRT_dd_dx(dr))
  est <- list(B = as.numeric(state$Bpars),
              A = if(any(signedA)) as.numeric(state$invspApars)[!signedA] else as.numeric(state$invspApars),
              C = as.numeric(state$logitCpars), D = as.numeric(state$logitDpars))
  ## Only blocks with enough free parameters to have a dispersion are updated.
  ## Discrimination is skipped beyond one dimension: its information carries a
  ## per-scale theta and the row-to-loading map is not a single index there.
  active <- names(est)[vapply(est, function(z) length(z) >= 3L, logical(1))]
  if(K > 1L) active <- setdiff(active, "A")
  if(!length(active)) return(NULL)
  V <- V[active]; est <- est[active]; P <- length(active)
  ## One block per ITEM, over that item's FREE parameters. This used to group
  ## by B_ref, which is the free-difficulty index: the same thing while every
  ## difficulty is free, but with anchors the rows of an item with a fixed
  ## difficulty fell into group 0 and were dropped from every block, the
  ## unused trailing slices were prior-only and each added log tau to the
  ## marginal, and a fixed loading or asymptote was integrated over as if it
  ## were free. A fixed parameter is not integrated at all, so its V is zeroed
  ## on that item's rows and the objective puts a unit on its diagonal, which
  ## leaves the determinant that of the item's free block.
  item <- as.integer(row_context$items)
  free_row <- list(B = context$B_ref > 0L, A = aref > 0L,
                   C = context$C_ref > 0L, D = context$D_ref > 0L)[active]
  for(b in active){
    off <- !free_row[[b]]
    if(any(off)) V[[b]][off] <- 0
  }
  ## The A block is active only at K = 1, where fixedAlog is per item.
  fixed_flag <- list(B = sdat$fixedB, A = sdat$fixedAlog,
                     C = sdat$fixedClogit, D = sdat$fixedDlogit)[active]
  fixed_item <- matrix(vapply(fixed_flag, function(z) as.integer(z) == 1L, logical(ni)),
                       nrow = ni, ncol = P)
  scat <- function(x){
    agg <- rowsum(x, item); out <- numeric(ni)
    out[as.integer(rownames(agg))] <- as.numeric(agg); out
  }
  Sbase <- array(0, c(P, P, ni))
  for(b1 in seq_len(P)) for(b2 in b1:P){
    v <- scat(V[[b1]] * V[[b2]] * wcorr)
    Sbase[b1, b2, ] <- v
    if(b2 > b1) Sbase[b2, b1, ] <- v
  }
  ## The centre each block's spread is measured from: where estMeans leaves a
  ## centre fixed, that fixed value, which is the centre the fit's prior uses;
  ## otherwise NA, and the objective profiles it out as the estimates' mean,
  ## which is what the update then sets it to. It used the estimates' mean in
  ## both cases, so with a fixed centre tau was the spread about a point the
  ## prior was not centred on: joint-MAP loadings averaging 2-3 on the raw
  ## scale, against a fixed centre of .542, got a tight tau about their own
  ## mean that the fit then applied about .542.
  fixed_mean <- c(B = "fixedBMean", A = "fixedAMean", C = "fixedCMean", D = "fixedDMean")
  mean_names <- c(B = "BMeandat", A = "invspAMeandat", C = "logitCMeandat", D = "logitDMeandat")
  centre <- vapply(active, function(b)
    if(identical(as.integer(sdat[[fixed_mean[[b]]]])[1], 1L)) as.numeric(sdat[[mean_names[[b]]]])[1]
    else NA_real_, numeric(1))
  out <- list(Sbase = Sbase, est = est, active = active, P = P, ni = ni, centre = centre,
              fixed_item = if(any(fixed_item)) fixed_item else NULL)
  ## Items whose loading is signed are still integrated over, with the A
  ## prior precision held where it is, so that tau_A is fitted to the
  ## softplus loadings alone.
  if(any(signedA) && "A" %in% active){
    srow <- rep(0, length(ids)); srow[keep] <- as.numeric(signedA[aref[keep]])
    out$signed_item <- scat(srow) > 0
    out$tauA_held <- max(as.numeric(sdat$invspASD)[1], 1e-8)
  }
  out
}

## Negative profile log marginal at prior SDs exp(logtau).
bigIRT_laplace_hyper_objective <- function(logtau, pieces, fixed_tau = NULL){
  ## fixed_tau holds blocks that have been frozen; only the free entries vary.
  tau <- if(is.null(fixed_tau)) exp(logtau) else {
    z <- fixed_tau; z[is.na(z)] <- exp(logtau); z
  }
  if(any(!is.finite(tau)) || any(tau <= 0)) return(1e10)
  P <- pieces$P
  pen <- 0
  for(b in seq_len(P)){
    e <- pieces$est[[b]]
    mu <- if(length(pieces$centre) >= b && is.finite(pieces$centre[b])) pieces$centre[b] else mean(e)
    pen <- pen - sum((e - mu)^2) / (2 * tau[b]^2) - length(e) * log(tau[b])
  }
  add <- diag(1 / tau^2, P)
  ## An item with a signed loading keeps its A precision at the held value.
  add_signed <- NULL
  if(!is.null(pieces$signed_item)){
    add_signed <- add
    iA <- match("A", pieces$active)
    add_signed[iA, iA] <- 1 / pieces$tauA_held^2
  }
  ld <- 0
  for(j in seq_len(pieces$ni)){
    Pj <- if(!is.null(add_signed) && pieces$signed_item[j]) add_signed else add
    ## A parameter fixed on this item is not integrated over: unit diagonal,
    ## and its row and column of Sbase are zero.
    if(!is.null(pieces$fixed_item) && any(pieces$fixed_item[j, ]))
      diag(Pj)[pieces$fixed_item[j, ]] <- 1
    Sj <- pieces$Sbase[, , j] + Pj
    d <- suppressWarnings(determinant(Sj, logarithm = TRUE))
    if(!is.finite(d$modulus) || d$sign <= 0) return(1e10)
    ld <- ld + as.numeric(d$modulus)
  }
  -(pen - 0.5 * ld)
}

## Update sdat's prior SDs (and free means) from one fit.
bigIRT_laplace_hyper_update <- function(state, sdat, context, row_effective, row_context,
                                        posterior, thetaBase, min_sd = 1e-3, max_sd = 1e3,
                                        fixed = character(0)){
  pieces <- bigIRT_laplace_hyper_pieces(state, sdat, context, row_effective,
                                        row_context, posterior, thetaBase)
  if(is.null(pieces)) return(list(sdat = sdat, tau = NULL))
  sd_names <- c(B = "BSDx", A = "invspASD", C = "logitCSD", D = "logitDSD")
  mean_names <- c(B = "BMeandat", A = "invspAMeandat", C = "logitCMeandat", D = "logitDMeandat")
  fixed_mean <- c(B = "fixedBMean", A = "fixedAMean", C = "fixedCMean", D = "fixedDMean")
  start <- vapply(pieces$active, function(nm)
    max(as.numeric(sdat[[sd_names[[nm]]]])[1], min_sd), numeric(1))
  frozen <- pieces$active %in% fixed
  if(all(frozen)) return(list(sdat = sdat, tau = setNames(start, pieces$active)))
  fixed_tau <- ifelse(frozen, start, NA_real_)
  free_start <- log(start[!frozen])
  opt <- if(length(free_start) == 1L)
    stats::optim(free_start, bigIRT_laplace_hyper_objective, pieces = pieces,
                 fixed_tau = fixed_tau, method = "Brent",
                 lower = log(min_sd), upper = log(max_sd))
  else
    stats::optim(free_start, bigIRT_laplace_hyper_objective, pieces = pieces,
                 fixed_tau = fixed_tau, method = "Nelder-Mead",
                 control = list(maxit = 200, reltol = 1e-8))
  tau <- start
  tau[!frozen] <- pmin(pmax(exp(opt$par), min_sd), max_sd)
  names(tau) <- pieces$active
  for(b in seq_along(pieces$active)){
    nm <- pieces$active[b]
    if(frozen[b]) next
    sdat[[sd_names[[nm]]]] <- tau[b]
    if(identical(as.integer(sdat[[fixed_mean[[nm]]]]), 0L))
      sdat[[mean_names[[nm]]]] <- mean(pieces$est[[b]])
  }
  list(sdat = sdat, tau = tau)
}
