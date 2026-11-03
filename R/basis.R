## Covariate bases, shared by the score tests (R/scoreTest.R) and model
## building (R/modify.R, R/improveModel.R).
##
## There used to be three builders with different rules: treatment
## indicators built with model.matrix() in one (which drops rows with a
## missing value, so the basis came back shorter than the covariate) and by
## hand in the others; a spline of every value in one and of the observed
## values in another; and the decision "is this covariate categorical" taken
## four times by hand plus once with its own threshold. One basis and one
## decision now, and each caller states only how it centres.

## Whether a covariate is treated as categorical: a factor, character or
## logical, or numeric with at most `few` distinct observed values. Read as
## continuous, a 0/1 indicator that is rarely 1 got an effect contrast of zero
## in the DIF screens (on Mindsteps, repeated attempts: 434 items significant,
## none passing the effect floor).
bigIRT_is_categorical <- function(z, few = 4L)
  is.factor(z) || is.character(z) || is.logical(z) || length(unique(stats::na.omit(z))) <= few

## The basis of a covariate over its units, uncentred, with a missing value's
## row missing:
## - "factor": treatment indicators of every level but the first, named by
##   level; NULL with fewer than two levels.
## - "linear": the value itself, one column named "linear".
## - "spline": a natural spline with `df` degrees of freedom, knots from the
##   observed values; attribute `at` evaluates it at new values.
bigIRT_covariate_basis <- function(z, form = c("factor", "linear", "spline"), df = 3L){
  form <- match.arg(form)
  if(form == "factor"){
    f <- factor(z)
    if(nlevels(f) < 2L) return(NULL)
    lv <- levels(f)[-1L]
    B <- matrix(vapply(lv, function(l) as.numeric(f == l), numeric(length(f))),
      nrow = length(f), dimnames = list(NULL, lv))
    return(B)
  }
  z <- as.numeric(z)
  if(form == "linear") return(matrix(z, ncol = 1L, dimnames = list(NULL, "linear")))
  nsb <- splines::ns(z, df = df)
  B <- matrix(as.numeric(nsb), nrow = length(z), dimnames = list(NULL, paste0("ns", seq_len(ncol(nsb)))))
  attr(B, "at") <- function(q) matrix(stats::predict(nsb, q), nrow = length(q))
  B
}
