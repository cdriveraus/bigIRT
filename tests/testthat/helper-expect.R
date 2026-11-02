## all.equal()'s absolute comparison (scale = 1): the mean absolute difference
## must be below `tolerance`. The third edition's expect_equal() has no
## `scale`; it ignores one with a warning, which would quietly turn these
## comparisons relative.
expect_equal_abs <- function(object, expected, tolerance){
  res <- all.equal(object, expected, tolerance = tolerance, scale = 1)
  expect(isTRUE(res), sprintf("%s not equal to %s (absolute tolerance %g): %s",
    deparse1(substitute(object)), deparse1(substitute(expected)), tolerance,
    paste(res, collapse = "; ")))
  invisible(object)
}

## An absolute bound, element by element: every element of `object` within
## `tolerance` of `expected`. The second edition's expect_equal() let numbers
## pass whenever this held, whatever their relative difference
## (compare.numeric's fallback), and the recovery checks written under it
## were calibrated to that. The third edition's test is relative to
## `expected` alone, which on a correlation of .3 turns a tolerance of .08
## into .024.
expect_within <- function(object, expected, tolerance, info = NULL){
  x <- as.numeric(object); y <- as.numeric(expected)
  d <- if(length(x) == length(y)) abs(x - y) else NA_real_
  expect(all(is.finite(d)) && all(d < tolerance),
    sprintf("%s is not within %g of %s: largest difference %s%s",
      deparse1(substitute(object)), tolerance, deparse1(substitute(expected)),
      if(length(x) == length(y)) format(max(d), digits = 3) else "(lengths differ)",
      if(is.null(info)) "" else paste0(" (", info, ")")))
  invisible(object)
}
