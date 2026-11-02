## An Rcpp::stop() in an entry point without BEGIN_RCPP/END_RCPP is a C++
## exception leaving an extern "C" function, which terminates the R session
## instead of raising an error. Four entry points had no guard until November
## 2026; these call two of them with inconsistent dimensions.

test_that("the correlation gradient kernel raises an R error on bad input", {
  K <- 2L; N <- 5L
  expect_error(.Call(bigIRT:::`_bigIRT_laplace_corr_grad_cpp_impl`,
    matrix(0, N, K),               # theta_mode
    array(0, c(K, K, N - 1L)),     # covariance: one person short
    array(0, c(K, K, N)),          # precision
    c(0, 0), c(1, 1), 0.3,         # prior_mean, ability_sd, corr_par
    matrix(0, N, K), 1L, 1e-6),    # logdet_slope, paramization, jitter
    "covariance must have dimensions")
})

test_that("personCovarianceMatrices' kernel raises an R error on bad input", {
  ## Two persons, but a prior precision for one: the first check fires.
  expect_error(.Call(bigIRT:::`_bigIRT_person_covariance_cpp_impl`,
    1:2, matrix(0, 2, 2), c(0, 0), c(0, 0), c(1, 1),
    c(1L, 2L, 3L), c(0L, 1L), c(1, 1), array(0, c(2, 2, 1)), 1e-6, 4L, FALSE),
    "prior_precision must have dimensions")
})
