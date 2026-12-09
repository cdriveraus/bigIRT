## Coercion to a mirt object.
##
## One conversion buys the whole classical diagnostic suite -- itemfit() with
## S-X squared and G squared, personfit(), M2(), residuals() for Yen's Q3 and
## local dependence, itemplot(), empirical_plot(), DIF() -- none of which is
## worth reimplementing here, because all of them need the wide person-by-item
## matrix and that, not the arithmetic, is the binding constraint.
##
## Which is also this bridge's limit. bigIRT exists to fit data that never
## becomes a wide matrix; anything that does not fit in memory as one cannot
## cross, and `max_cells` says so rather than letting R try.
##
## The parameterisations differ and the translation is the part that can be
## silently wrong:
##   bigIRT   p = C + (D - C) logistic(A theta - B)
##   mirt     p = g + (u - g) logistic(a1 theta + d)
## so a1 = A, d = -B, g = C, u = D. as.mirt() asserts that against mirt's own
## trace lines (bigIRT_mirt_curve_check) rather than trusting it, because a
## coercion that is quietly wrong produces diagnostics that look entirely
## reasonable.

## Wide response matrix from a fit, persons by items, NA where unanswered.
bigIRT_wide_responses <- function(fit, max_cells = 5e7){
  sdat <- fit$prepared
  ns <- as.integer(sdat$Nsubs); ni <- as.integer(sdat$Nitems)
  if(as.numeric(ns) * as.numeric(ni) > max_cells)
    stop(sprintf(paste0("A wide matrix for this fit would be %d x %d = %.1f billion cells. ",
      "That is what bigIRT exists to avoid; use the native diagnostics, or raise ",
      "`max_cells` if you really have the memory."), ns, ni, ns * as.numeric(ni) / 1e9))
  W <- matrix(NA_real_, nrow = ns, ncol = ni)
  W[cbind(as.integer(sdat$id), as.integer(sdat$item))] <- as.numeric(sdat$score)
  ip <- as.data.frame(fit$itemPars)
  colnames(W) <- if("Item" %in% names(ip)) as.character(ip$Item) else paste0("item", seq_len(ni))
  W
}

## Which mirt item type covers the parameters this fit actually estimated.
bigIRT_mirt_itemtype <- function(ip){
  cc <- if("C" %in% names(ip)) as.numeric(ip$C) else rep(0, nrow(ip))
  dd <- if("D" %in% names(ip)) as.numeric(ip$D) else rep(1, nrow(ip))
  cc[!is.finite(cc)] <- 0; dd[!is.finite(dd)] <- 1
  has_c <- any(abs(cc) > 1e-8)
  has_d <- any(abs(dd - 1) > 1e-8)
  if(has_c && has_d) "4PL" else if(has_c) "3PL" else "2PL"
}

## Confirmatory model string from the fitted loading pattern.
bigIRT_mirt_model <- function(A, item_names){
  K <- ncol(A)
  if(K == 1L) return(1L)
  lines <- character(0)
  for(k in seq_len(K)){
    idx <- which(abs(A[, k]) > 1e-10)
    if(!length(idx)) next
    lines <- c(lines, sprintf("F%d = %s", k, paste(idx, collapse = ",")))
  }
  mirt::mirt.model(paste(lines, collapse = "\n"))
}

## Build a mirt object holding this fit's parameters, without estimating.
##
## `TOL = NaN` is mirt's own way of saying evaluate here and stop; every item
## parameter is marked fixed as well, so nothing can drift.
#' Coerce a fit to a fixed-parameter mirt object
#'
#' Opens mirt's diagnostic suite -- `itemfit()`, `personfit()`, `M2()`,
#' `residuals(type = "Q3")`, `itemplot()`, `DIF()` -- none of which is worth
#' reimplementing, because all of them need the wide person-by-item matrix and
#' that, not the arithmetic, is the binding constraint. Data too large to hold
#' as one cannot cross, and is refused rather than attempted.
#'
#' The two packages parameterise the response function differently, and a
#' translation that is quietly wrong produces diagnostics that look entirely
#' reasonable. So by default the coerced object's own trace lines are compared
#' with bigIRT's response function for every item, on a grid of abilities that
#' moves each dimension alone and all of them together, and a difference
#' beyond `1e-6` in any probability is an error. This checks the translation
#' and nothing else: it involves no integration over abilities, so it cannot
#' confuse a coercion error with the difference between Laplace and
#' quadrature.
#'
#' @param fit A fitted object from [fitIRT()].
#' @param max_cells Numeric. Refuse a wide matrix larger than this.
#' @param verbose Logical. Passed to `mirt::mirt()`.
#' @param check Logical. Verify the response curves, as above.
#'
#' @return A `SingleGroupClass` object with every parameter fixed at this
#'   fit's values. With `check = TRUE`, `attr(, "bigIRT")$curve_check` holds
#'   the largest probability difference found and the item it was found on.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("mirt", quietly = TRUE)) {
#' set.seed(1)
#' sim <- simIRT(Nsubs = 300, Nitems = 15, NitemsAnswered = 15, ASD = .2, BSD = 1,
#'   logitCMean = -20, logitCSD = 0)
#' fit <- fitIRT(sim$dat, pl = 2, cores = 1, verbose = 0)
#' m <- as.mirt(fit)
#' ## Every item's response curve was checked against the fit's own.
#' attr(m, "bigIRT")$curve_check
#' head(mirt::coef(m, simplify = TRUE)$items)
#' }
#' }
#' @export
as.mirt <- function(fit, max_cells = 5e7, verbose = FALSE, check = TRUE){
  if(!requireNamespace("mirt", quietly = TRUE))
    stop("as.mirt needs the 'mirt' package. install.packages('mirt')")
  ip <- as.data.frame(fit$itemPars)
  if(!nrow(ip)) stop("This fit carries no item parameters.")
  W <- bigIRT_wide_responses(fit, max_cells = max_cells)
  A <- as.matrix(fit$pars$A)
  if(nrow(A) != ncol(W)) stop("Item parameter and response matrix dimensions disagree.")
  K <- ncol(A)
  itemtype <- bigIRT_mirt_itemtype(ip)
  model <- bigIRT_mirt_model(A, colnames(W))

  b <- as.numeric(ip$B)
  cc <- if("C" %in% names(ip)) as.numeric(ip$C) else rep(0, nrow(ip))
  dd <- if("D" %in% names(ip)) as.numeric(ip$D) else rep(1, nrow(ip))
  cc[!is.finite(cc)] <- 0; dd[!is.finite(dd)] <- 1

  pars <- mirt::mirt(W, model, itemtype = itemtype, pars = "values")
  items <- colnames(W)
  for(j in seq_along(items)){
    rows <- pars$item == items[j]
    for(k in seq_len(K)){
      nm <- paste0("a", k)
      sel <- rows & pars$name == nm
      if(any(sel)) pars$value[sel] <- A[j, k]
    }
    sel <- rows & pars$name == "d";  if(any(sel)) pars$value[sel] <- -b[j]
    sel <- rows & pars$name == "g";  if(any(sel)) pars$value[sel] <- cc[j]
    sel <- rows & pars$name == "u";  if(any(sel)) pars$value[sel] <- dd[j]
  }
  ## Guessing and upper asymptote are bounded in (0,1) and mirt's template
  ## carries rows for them even under 2PL and 3PL, where bigIRT leaves them at
  ## their limits. Nudge off the exact boundary so any internal logit stays
  ## finite, but by far less than the tolerance the coercion is checked at: a
  ## 1e-4 nudge would move every 2PL and 3PL trace line by exactly that much,
  ## which reads as a parameterisation error.
  gu <- pars$name %in% c("g", "u")
  pars$value[gu] <- pmin(pmax(pars$value[gu], 1e-9), 1 - 1e-9)
  pars$est <- FALSE

  m <- mirt::mirt(W, model, itemtype = itemtype, pars = pars, TOL = NaN,
    verbose = isTRUE(verbose))
  attr(m, "bigIRT") <- list(itemtype = itemtype, dimensions = K,
    persons = nrow(W), items = ncol(W))
  if(isTRUE(check)){
    ck <- bigIRT_mirt_curve_check(fit, m)
    if(!(ck$max_abs_difference <= ck$tolerance))
      stop(sprintf(paste0("The mirt object does not reproduce this fit's response curves: ",
        "a probability differs by %.2e on item %s. Diagnostics taken through it would be wrong."),
        ck$max_abs_difference, colnames(W)[ck$worst_item]), call. = FALSE)
    attr(m, "bigIRT")$curve_check <- ck
  }
  m
}

## The largest difference between mirt's trace lines for `mirt_fit` and
## bigIRT's response function, over every item. The abilities move each
## dimension alone (the other dimensions at zero) and then all of them
## together, with equal and with alternating signs, so a loading carried to the
## wrong dimension shows up as well as a wrong intercept or asymptote.
bigIRT_mirt_curve_check <- function(fit, mirt_fit, theta = seq(-3, 3, 0.5), tolerance = 1e-6){
  ip <- as.data.frame(fit$itemPars)
  A <- as.matrix(fit$pars$A)
  K <- ncol(A)
  b <- as.numeric(ip$B)
  cc <- if("C" %in% names(ip)) as.numeric(ip$C) else rep(0, nrow(ip))
  dd <- if("D" %in% names(ip)) as.numeric(ip$D) else rep(1, nrow(ip))
  cc[!is.finite(cc)] <- 0; dd[!is.finite(dd)] <- 1
  Th <- do.call(rbind, lapply(seq_len(K), function(k){
    x <- matrix(0, length(theta), K); x[, k] <- theta; x }))
  if(K > 1L){
    alternating <- rep_len(c(1, -1), K)
    Th <- rbind(Th, outer(theta, rep(1, K)), outer(theta, alternating))
  }
  worst <- 0; worst_item <- NA_integer_
  for(j in seq_len(nrow(A))){
    pm <- mirt::probtrace(mirt::extract.item(mirt_fit, j), Th)[, 2]
    pb <- bigIRT_icc(as.numeric(Th %*% A[j, ]) - b[j], cc[j], dd[j])
    dmax <- max(abs(pm - pb))
    if(!is.finite(dmax)) dmax <- Inf
    if(dmax > worst){ worst <- dmax; worst_item <- j }
  }
  list(max_abs_difference = worst, worst_item = worst_item, items_checked = nrow(A),
    tolerance = tolerance)
}
