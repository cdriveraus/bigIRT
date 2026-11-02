## Test helper (sourced by testthat before the tests): the per-response
## probability of the observed response, recomputed in R from the reported
## parameters, in the caller's input row order so that it lines up with
## fit$pars$p. Moved here from R/fitIRT.R, where only a test used it.
checkP <- function(fit){
  sd <- fit$prepared
  A <- as.matrix(fit$pars$A)
  it <- sd$item; id <- sd$id
  eta <- rowSums(A[it, , drop = FALSE] * as.matrix(fit$pars$Ability)[id, , drop = FALSE]) -
    fit$itemPars$B[it]
  p <- fit$itemPars$C[it] + (fit$itemPars$D[it] - fit$itemPars$C[it]) * stats::plogis(eta)
  p <- ifelse(sd$score == 0, 1 - p, p)
  orig <- as.integer(sd$originalRow)
  if(length(orig) == length(p) && !anyNA(orig)){
    out <- rep(NA_real_, max(orig))
    out[orig] <- p
    return(out)
  }
  p
}
