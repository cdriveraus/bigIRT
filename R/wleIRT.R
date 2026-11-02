optimBisection <- function(fn, maxiter=200,tol=.001,mn=-5, mx=5,...){

  ## Widen or pull in the bracket until both endpoints can be evaluated and
  ## straddle a root. A response pattern with no interior root -- every item
  ## correct, or none -- never straddles one, so the attempt count has to end
  ## the search: previously the counter was set once and only ever cleared by
  ## success, and such a person sent this into an unbreakable loop.
  fnmn <- NA_real_
  fnmx <- NA_real_
  bracketed <- FALSE
  for(attempt in seq_len(10L)){
    fnmn <- fn(mn, ...)
    fnmx <- fn(mx, ...)
    if(is.na(fnmn) || is.na(fnmx)){
      width <- mx - mn
      if(is.na(fnmn)) mn <- mn + width / 3
      if(is.na(fnmx)) mx <- mx - width / 3
      next
    }
    if(sign(fnmn) != sign(fnmx)){
      bracketed <- TRUE
      break
    }
    ## Widen both ways by the current width. Computing it once matters: taking
    ## mx - mn again after moving mn made the upper expansion twice the lower.
    width <- mx - mn
    mn <- mn - width
    mx <- mx + width
  }

  ## No bracket means no root to report. Returning the midpoint of whatever
  ## interval the search happened to end on invents an estimate: on a fit with
  ## runaway discriminations the gradient is not computable over half the range,
  ## no person brackets, and every one of them comes back with the same
  ## fabricated number. NA says what is true.
  if(!bracketed) return(NA_real_)

  iter=0 #iteration counter
  step=  (mx-mn)/2 #initial step size

  while(abs(step) > tol && iter < maxiter){ #while step size is greater than tolerance and iteration count is below limit
    iter <- iter + 1 #update iteration counter
    fnnew <- fn(mn+step,...) #compute new function result (probability)
    if(sign(fnnew) == sign(fnmn)) mn <- mn+step else mx <- mn+step #if midpoint is same sign as min, set midpoint as new min, else set as new max
    step=  (mx-mn)/2 #next step is halfway between min and max
  } #finish iteration loop

  return(mn+step) #return mid point of final max and min
}


## Warm's weighted-likelihood estimating function, in the parameterisation
## fitIRT reports: p = c + (d - c) g, g = logistic(a theta - b), so B is an
## intercept, not a difficulty. (Until November 2026 this took
## logistic(a (theta - b)), the difficulty form, which is wrong for every item
## with a != 1, and dropped d.) The root of
##   sum (y - p) p' / (p (1 - p)) + J / (2 I),
##   I = sum p'^2 / (p (1 - p)),  J = sum p' p'' / (p (1 - p)),
## is the WLE. Where a probability rounds to 0 or 1 the terms are NaN, and
## optimBisection reads that as "not computable here".
wleGradComplete <- function(theta, A, B, C, D, score){
  g <- stats::plogis(A * theta - B)
  u <- D - C
  p <- C + u * g
  dp <- u * A * g * (1 - g)
  d2p <- u * A^2 * g * (1 - g) * (1 - 2 * g)
  q <- p * (1 - p)
  I <- sum(dp^2 / q)
  J <- sum(dp * d2p / q)
  sum((score - p) * dp / q) + J / (2 * I)
}


wleSEnumeric <- function(theta, A, B, C, D, score){
  sqrt(abs(1/ (
    (wleGradComplete(theta - .01, A = A, B = B, C = C, D = D, score = score) -
        wleGradComplete(theta + .01, A = A, B = B, C = C, D = D, score = score)) / .02)))
}

## Per-response item parameters as the fit reports them: the row-effective
## values when the fit carries them (item covariates included), the item-level
## ones otherwise. Loadings come back as a response-by-dimension matrix.
bigIRT_wle_row_pars <- function(fit){
  sdat <- fit$prepared
  K <- as.integer(sdat$Nscales)
  re <- fit$rowEffective
  if(!is.null(re) && !is.null(re$loadings)){
    return(list(a = matrix(as.numeric(re$loadings), ncol = K), b = as.numeric(re$b),
      c = as.numeric(re$c), d = as.numeric(re$d)))
  }
  if(any(c(sdat$NAitemPreds, sdat$NBitemPreds, sdat$NCitemPreds, sdat$NDitemPreds) > 0))
    stop("wleIRT: this fit has item covariates but carries no row-effective item parameters.",
      call. = FALSE)
  it <- as.integer(sdat$item)
  A <- fit$pars$A
  A <- if(!is.null(dim(A)) && length(dim(A)) == 2) matrix(as.numeric(A), ncol = K) else
    matrix(as.numeric(A), ncol = 1L)
  list(a = A[it, , drop = FALSE], b = as.numeric(fit$pars$B)[it],
    c = as.numeric(fit$pars$C)[it], d = as.numeric(fit$pars$D)[it])
}


#' Compute Weighted Likelihood Estimate (WLE) and Standard Error (SE)
#'
#' Computes the WLE and SE for each subject and scale in a bigIRT model.
#'
#' The item parameters are the fit's own, in its parameterisation
#' (\eqn{p = c + (d - c)\,\mathrm{logistic}(a\theta - b)}), per response, so
#' item covariates are included. The estimate uses every response the person
#' gave, held-out rows included, and neither the ability prior nor person
#' covariates: it is a likelihood-based score, which is the point of a WLE.
#' Each scale is estimated separately from the responses to its items; with
#' cross-loadings only the loading on that scale is used, and a warning says so.
#'
#' @param fit A fitted object returned by [fitIRT()].
#'
#' @return A list with:
#' \describe{
#'   \item{wle}{Matrix of weighted likelihood estimates by subject and scale.}
#'   \item{wleSE}{Matrix of approximate standard errors for `wle`.}
#' }
#'
#' @export
#'
#' @examples
#' sim <- simIRT(Nsubs = 60, Nitems = 20, Nscales = 1)
#' fit <- fitIRT(sim$dat, pl = 2, cores = 1, dropPerfectScores = FALSE)
#' wle <- wleIRT(fit)
#' str(wle)
wleIRT <- function(fit){
  sdat <- fit$prepared
  N <- as.integer(sdat$Nsubs)
  K <- as.integer(sdat$Nscales)
  wle <- matrix(NA_real_, nrow = N, ncol = K)
  wleSE <- matrix(NA_real_, nrow = N, ncol = K)
  rp <- bigIRT_wle_row_pars(fit)
  id <- as.integer(sdat$id)
  sc <- as.integer(sdat$scale)
  score <- as.numeric(sdat$score)

  ## Each scale is estimated on its own, from the responses to its items, as a
  ## unidimensional WLE. A response that also loads on another dimension has
  ## that loading ignored, which is only exact for simple structure.
  if(K > 1L){
    off <- rp$a
    off[cbind(seq_len(nrow(off)), sc)] <- 0
    if(any(off != 0, na.rm = TRUE))
      warning("wleIRT: some items load on more than one dimension; each scale's ",
        "estimate uses only the loading on that scale.", call. = FALSE)
  }

  ## One pass to group the responses by person and scale; the old per-person
  ## `%in%` scan was quadratic in the data.
  cells <- split(seq_along(id), id + (sc - 1L) * N)
  for(key in names(cells)){
    r <- cells[[key]]
    k <- as.integer(key)
    i <- (k - 1L) %% N + 1L
    j <- (k - 1L) %/% N + 1L
    A_sel <- rp$a[cbind(r, j)]
    wle[i, j] <- optimBisection(fn = wleGradComplete,
      A = A_sel, B = rp$b[r], C = rp$c[r], D = rp$d[r], score = score[r])
    wleSE[i, j] <- wleSEnumeric(theta = wle[i, j],
      A = A_sel, B = rp$b[r], C = rp$c[r], D = rp$d[r], score = score[r])
  }
  nfail <- sum(is.na(wle))
  if(nfail)
    warning(sprintf(
      "wleIRT: no weighted likelihood estimate exists for %d of %d person-scale cells. This happens when the item parameters leave the gradient uncomputable over part of the ability range, which extreme discriminations will do.",
      nfail, length(wle)), call. = FALSE)
  return(list(wle=wle,wleSE=wleSE))
}



