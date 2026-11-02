## An Rcpp::stop() in an entry point without BEGIN_RCPP/END_RCPP is a C++
## exception leaving an extern "C" function, which terminates the R session
## instead of raising an error. Four entry points had no guard until November
## 2026; these call two of them with inconsistent dimensions.

test_that("the correlation gradient kernel raises an R error on bad input", {
  K <- 2L; N <- 5L
  expect_error(.Call(bigIRT:::`_bigIRT_laplace_corr_grad_cpp_impl`,
    matrix(0, N, K),               # theta_mode
    array(0, c(K, K, N - 1L)),     # covariance: one person short
    array(0, c(K, K, N - 1L)),     # its mode-adjoint counterpart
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

## direct_block_fg calls the person step and the item block itself. While
## those were R entry points, each with its own guard, an error inside one
## became an R error there and jumped straight over direct_block_fg's live
## C++ objects, skipping their destructors. They are plain C++ functions now,
## so the error propagates as an exception to direct_block_fg's own guard.
## This test passes against the old code too: what was wrong there was the
## skipped destructors, which nothing at the R level can see. It pins that the
## error still arrives, with its message, through the new route.
test_that("an error inside the nested person step surfaces from direct_block_fg", {
  N <- 2L; K <- 1L
  call_fg <- function(prior_rows){
    bigIRT:::bigIRT_laplace_direct_block_fg_cpp_impl(
      id = 1:N, score = c(1L, 0L), theta_init = matrix(0, N, K),
      person_pred = matrix(0, N, 0), fixed_ability = matrix(0L, N, K),
      fixed_ability_value = matrix(0, N, K),
      A_ref = matrix(1L, N, K), A_fixed_value = matrix(0, N, K), A_pred = matrix(0, N, 0),
      A_signed = 0L,
      B_ref = c(1L, 1L), B_fixed_value = c(0, 0), B_pred = matrix(0, N, 0),
      C_ref = c(0L, 0L), C_fixed_value = c(0, 0), C_pred = matrix(0, N, 0),
      D_ref = c(0L, 0L), D_fixed_value = c(1, 1), D_pred = matrix(0, N, 0),
      Abilitybeta = matrix(0, 0, K), invspApars = 0.5, invspAbeta = matrix(0, 0, 1),
      Bpars = 0, Bbeta = matrix(0, 0, 1), logitCpars = numeric(0), logitCbeta = matrix(0, 0, 1),
      logitDpars = numeric(0), logitDbeta = matrix(0, 0, 1),
      prior_mean = matrix(0, prior_rows, K), prior_precision = array(1, c(K, K, N)),
      free_mask = matrix(1L, N, K),
      jitter = 1e-8, max_attempts = 4L, max_iter = 50L, tol = 1e-10)
  }
  ## One prior row for two persons: the person step's own check fires.
  expect_error(call_fg(N - 1L), "Unexpected dimensions in Laplace person-step block inputs")
  ## And the session is intact afterwards.
  expect_true(is.list(call_fg(N)))
})
