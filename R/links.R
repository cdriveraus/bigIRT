## The parameter links: the transforms between each item parameter and the
## raw coordinate it is estimated on, and their inverses. The native kernels
## use the same forms (src/bigirt_common.h).

## exp(x)/(1+exp(x)) overflows to NaN for x >~ 710.  plogis is the stable
## equivalent and matters whenever a fitted discrimination is extreme.
inv_logit <- function(x) stats::plogis(x)
logit <- function(x)  log(x)-log((1-x))

## Softplus and its inverse, in the form that cannot overflow. log1p(exp(x))
## is Inf beyond x = 709.78, and an unregularised fit can put a raw loading
## there. That form would report A = Inf where the native objective sees a
## finite loading, and the linear predictor would take Inf * 0 = NaN for every
## person whose ability on that dimension is exactly the prior mean. The
## branch is the C++ one (bigirt_softplus, src/bigirt_common.h), so R and the
## native kernels form the same loading to the last bit.
afunc <- function(x){
  out <- log1p(exp(-abs(x)))
  pos <- !is.na(x) & x > 0
  out[pos] <- x[pos] + out[pos]
  out
}
afunci <- function(x) x + log(-expm1(-x))

## The item curve, P(correct) = c + (d - c) logistic(eta), with eta = a'theta - b
## and b the intercept fitIRT reports. testInformation() and wleGradComplete()
## form the logistic themselves, because they need it again for the
## derivatives.
bigIRT_icc <- function(eta, c = 0, d = 1) c + (d - c) * stats::plogis(eta)

cfunc <- function(x) inv_logit(x)*.5
cfunci <- function(x) logit(x*2)
dfunc <- function(x) inv_logit(x)*.5+.5
