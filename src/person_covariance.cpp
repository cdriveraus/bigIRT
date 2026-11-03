#include <RcppEigen.h>
#include "bigirt_common.h"
using Eigen::MatrixXd;


extern "C" SEXP _bigIRT_person_covariance_cpp_impl(
    SEXP idSEXP,
    SEXP theta_meanSEXP,
    SEXP bSEXP,
    SEXP cSEXP,
    SEXP dSEXP,
    SEXP row_ptrSEXP,
    SEXP load_idxSEXP,
    SEXP load_valSEXP,
    SEXP prior_precisionSEXP,
    SEXP jitterSEXP,
    SEXP max_attemptsSEXP,
    SEXP return_precisionSEXP) {
  BEGIN_RCPP

  Rcpp::IntegerVector id(idSEXP);
  Rcpp::NumericMatrix theta_mean(theta_meanSEXP);
  Rcpp::NumericVector b(bSEXP);
  Rcpp::NumericVector c(cSEXP);
  Rcpp::NumericVector d(dSEXP);
  Rcpp::IntegerVector row_ptr(row_ptrSEXP);
  Rcpp::IntegerVector load_idx(load_idxSEXP);
  Rcpp::NumericVector load_val(load_valSEXP);
  Rcpp::NumericVector prior_precision(prior_precisionSEXP);
  const double jitter = Rcpp::as<double>(jitterSEXP);
  const int max_attempts = Rcpp::as<int>(max_attemptsSEXP);
  const bool return_precision = Rcpp::as<bool>(return_precisionSEXP);

  const int Nobs = id.size();
  const int Nsubs = theta_mean.nrow();
  const int K = theta_mean.ncol();
  Rcpp::IntegerVector prior_dim = prior_precision.attr("dim");
  if (prior_dim.size() != 3 || prior_dim[0] != K || prior_dim[1] != K || prior_dim[2] != Nsubs) {
    Rcpp::stop("prior_precision must have dimensions K x K x Nsubs.");
  }

  std::vector< MatrixXd > precision_store(Nsubs);
  for (int s = 0; s < Nsubs; ++s) {
    precision_store[s] = MatrixXd::Zero(K, K);
    for (int r = 0; r < K; ++r) {
      for (int cidx = 0; cidx < K; ++cidx) {
        precision_store[s](r, cidx) = prior_precision[r + K * cidx + K * K * s];
      }
    }
  }

  for (int obs = 0; obs < Nobs; ++obs) {
    const int subj = id[obs] - 1;
    if (subj < 0 || subj >= Nsubs) {
      Rcpp::stop("id must be coded from 1 to Nsubs.");
    }

    const int start = row_ptr[obs] - 1;
    const int end = row_ptr[obs + 1] - 1;

    double eta = -b[obs];
    for (int ptr = start; ptr < end; ++ptr) {
      const int k = load_idx[ptr] - 1;
      eta += load_val[ptr] * theta_mean(subj, k);
    }

    const double g = bigirt_inv_logit(eta);
    const double p = c[obs] + (d[obs] - c[obs]) * g;
    const double dp = (d[obs] - c[obs]) * g * (1.0 - g);
    const double denom = std::max(p * (1.0 - p), 1e-12);
    const double w = (dp * dp) / denom;

    if (w <= 0.0 || !R_finite(w)) continue;

    for (int ip = start; ip < end; ++ip) {
      const int ki = load_idx[ip] - 1;
      const double avi = load_val[ip];
      for (int jp = start; jp < end; ++jp) {
        const int kj = load_idx[jp] - 1;
        precision_store[subj](ki, kj) += w * avi * load_val[jp];
      }
    }
  }

  Rcpp::NumericVector covariance(K * K * Nsubs);
  covariance.attr("dim") = Rcpp::IntegerVector::create(K, K, Nsubs);
  Rcpp::NumericVector precision;
  Rcpp::NumericVector precision_chol;
  if (return_precision) {
    precision = Rcpp::NumericVector(K * K * Nsubs);
    precision_chol = Rcpp::NumericVector(K * K * Nsubs);
    precision.attr("dim") = Rcpp::IntegerVector::create(K, K, Nsubs);
    precision_chol.attr("dim") = Rcpp::IntegerVector::create(K, K, Nsubs);
  }
  Rcpp::NumericVector chol_jitter_used(Nsubs);

  const MatrixXd eye = MatrixXd::Identity(K, K);
  for (int s = 0; s < Nsubs; ++s) {
    MatrixXd Q = precision_store[s];
    Eigen::LLT<MatrixXd> llt;
    MatrixXd Q_try;
    double chol_jitter = jitter;
    const bool success = bigirt_jittered_llt(Q, Q_try, llt, jitter, max_attempts, chol_jitter);

    if (!success) {
      Rcpp::stop("Cholesky failed while building person covariance matrices.");
    }

    MatrixXd Sigma = llt.solve(eye);
    MatrixXd L;
    if (return_precision) {
      L = llt.matrixL();
    }
    chol_jitter_used[s] = chol_jitter;

    for (int r = 0; r < K; ++r) {
      for (int cidx = 0; cidx < K; ++cidx) {
        covariance[r + K * cidx + K * K * s] = Sigma(r, cidx);
        if (return_precision) {
          precision[r + K * cidx + K * K * s] = Q(r, cidx);
          precision_chol[r + K * cidx + K * K * s] = L(r, cidx);
        }
      }
    }
  }

  if (return_precision) {
    return Rcpp::List::create(
      Rcpp::Named("covariance") = covariance,
      Rcpp::Named("precision") = precision,
      Rcpp::Named("precision_chol") = precision_chol,
      Rcpp::Named("chol_jitter_used") = chol_jitter_used
    );
  }
  return Rcpp::List::create(
    Rcpp::Named("covariance") = covariance,
    Rcpp::Named("chol_jitter_used") = chol_jitter_used
  );
  END_RCPP
}

// Posterior SDs from a K x K x N array of per-person precisions: the square
// roots of the diagonal of each inverse, as an N x K matrix. fitIRT took them
// with an R loop of solve() over persons, a second per 100,000 persons in
// serial at the end of every fit. LU with partial pivoting, as solve() uses,
// so an indefinite precision gives the same NaN rather than an error.
extern "C" SEXP _bigIRT_precision_sd_cpp_impl(SEXP precisionSEXP) {
  BEGIN_RCPP
  Rcpp::NumericVector P(precisionSEXP);
  Rcpp::IntegerVector dim = P.attr("dim");
  if (dim.size() != 3 || dim[0] != dim[1]) Rcpp::stop("precision must be K x K x N.");
  const int K = dim[0], N = dim[2];
  Rcpp::NumericMatrix out(N, K);
  MatrixXd Pi(K, K);
  for (int i = 0; i < N; ++i) {
    std::copy(P.begin() + (R_xlen_t)i * K * K, P.begin() + (R_xlen_t)(i + 1) * K * K, Pi.data());
    const MatrixXd S = Pi.partialPivLu().inverse();
    for (int k = 0; k < K; ++k) out(i, k) = std::sqrt(S(k, k));
  }
  return out;
  END_RCPP
}

// The data term of the latent correlation's curvature
// (bigIRT_laplace_corr_curvature in R/laplaceOptimizer.R): for each person,
// W = D - D H^-1 D with D = H - P0, H the person's posterior precision and P0
// the prior's, symmetrised and returned as row i of an N x K^2 matrix
// (K x K column major). LU with partial pivoting, as R's solve() used.
extern "C" SEXP _bigIRT_corr_curvature_w_cpp_impl(SEXP HpSEXP, SEXP P0SEXP) {
  BEGIN_RCPP
  Rcpp::NumericVector Hp(HpSEXP);
  Rcpp::NumericMatrix P0r(P0SEXP);
  Rcpp::IntegerVector dim = Hp.attr("dim");
  if (dim.size() != 3 || dim[0] != dim[1]) Rcpp::stop("precision must be K x K x N.");
  const int K = dim[0], N = dim[2];
  if (P0r.nrow() != K || P0r.ncol() != K) Rcpp::stop("P0 must be K x K.");
  MatrixXd P0(K, K), H(K, K), D(K, K), W(K, K);
  std::copy(P0r.begin(), P0r.end(), P0.data());
  Rcpp::NumericMatrix out(N, K * K);
  for (int i = 0; i < N; ++i) {
    std::copy(Hp.begin() + (R_xlen_t)i * K * K, Hp.begin() + (R_xlen_t)(i + 1) * K * K, H.data());
    D = H - P0;
    W = D - D * H.partialPivLu().solve(D);
    W = (W + W.transpose()) / 2.0;
    for (int c = 0; c < K * K; ++c) out(i, c) = W.data()[c];
  }
  return out;
  END_RCPP
}
