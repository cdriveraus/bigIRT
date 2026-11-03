## One covariate basis (R/basis.R) for the score tests and model building.
## The score tests' own builder made factor indicators with model.matrix(),
## which drops a row with a missing value, so the basis came back shorter
## than the covariate it was meant to line up with.

test_that("a factor basis keeps a missing value's row, as missing", {
  z <- c("a", "b", NA, "b", "c")
  for(B in list(bigIRT_score_basis(z, "factor", 3L), bigIRT_covariate_basis(z, "factor"))){
    expect_equal(nrow(B), length(z))
    expect_true(all(is.na(B[3, ])))
    expect_equal(colnames(B), c("b", "c"))
    expect_equal(unname(B[c(1, 2, 4, 5), ]), cbind(c(0, 1, 1, 0), c(0, 0, 0, 1)))
  }
  expect_null(bigIRT_covariate_basis(c("a", "a", NA), "factor"))
  ## Model building wants no columns rather than NULL.
  expect_equal(dim(bigIRT_modify_basis(c("a", "a"), "factor")), c(2L, 0L))
})

test_that("the spline takes its knots from the observed values", {
  set.seed(2)
  z <- stats::rnorm(50); z[c(4, 9)] <- NA
  B <- bigIRT_covariate_basis(z, "spline", df = 3L)
  ok <- !is.na(z)
  expect_equal(unname(B[ok, ]), unname(matrix(as.numeric(splines::ns(z[ok], df = 3)), sum(ok))))
  expect_true(all(is.na(B[!ok, ])))
  expect_equal(attr(B, "at")(z[ok][1:3]), unname(B[ok, ][1:3, ]), ignore_attr = TRUE)
})

test_that("one rule decides what is categorical", {
  expect_true(bigIRT_is_categorical(c(0, 1, 1, 0)))
  expect_true(bigIRT_is_categorical(c(1, 2, 3, 4, NA)))
  expect_false(bigIRT_is_categorical(1:5))
  expect_true(bigIRT_is_categorical(c(TRUE, FALSE)))
  expect_true(bigIRT_is_categorical(letters[1:9]))
  expect_false(bigIRT_is_categorical(1:5, few = 4L))
  expect_true(bigIRT_is_categorical(1:5, few = 5L))
})
