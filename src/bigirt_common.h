// What every kernel shares: the scalar links, the probability clamp, and a
// read-only view of an R array.
//
// Each backend used to carry its own copies -- five inverse logits, four
// softplus functions (two of them worker members), four identical view
// structs under four names -- and the loading link was written out at each
// site. The Laplace, quadrature, MAP, second-order and Fisher objectives agree
// at a point only because these agree, so they are one definition here.
#ifndef BIGIRT_COMMON_H
#define BIGIRT_COMMON_H

#include <RcppEigen.h>
#include <cmath>
#include <cstddef>
#include <memory>
#include <vector>
#include "bigirt_obsindex.h"

inline double bigirt_inv_logit(const double x) {
  if (x >= 0.0) { const double z = std::exp(-x); return 1.0 / (1.0 + z); }
  const double z = std::exp(x); return z / (1.0 + z);
}

inline double bigirt_softplus(const double x) {
  return x > 0.0 ? x + std::log1p(std::exp(-x)) : std::log1p(std::exp(x));
}

// The response probability is kept inside [1e-12, 1 - 1e-12] by every kernel,
// so the objectives agree even where an asymptote meets the boundary.
inline double bigirt_clamp_prob(const double p) {
  if (p < 1e-12) return 1e-12;
  if (p > 1.0 - 1e-12) return 1.0 - 1e-12;
  return p;
}

// THE LOADING LINK. A free loading is softplus(raw), which keeps it positive,
// and that positivity is what fixes the sign of each latent dimension. A
// loading marked signed (fitIRT's signedLoadings, for cross-loadings) takes
// the identity instead: loading = raw, d loading / d raw = 1, second
// derivative 0. Which is which arrives as `A_signed`, one integer per free
// loading in the order of invspApars, 1 for the identity link -- an array of
// its own rather than a code folded into A_ref or A_fixed_value, so no
// existing meaning changes. The R mirrors (bigIRT_row_effective and the
// metric) follow the same rule.
inline double bigirt_loading_value(const double raw, const bool identity) {
  return identity ? raw : bigirt_softplus(raw);
}
// The loading and its slope in the raw parameter.
inline void bigirt_loading(const double raw, const bool identity, double& a, double& slope) {
  if (identity) { a = raw; slope = 1.0; }
  else { a = bigirt_softplus(raw); slope = bigirt_inv_logit(raw); }
}

// A read-only view of an R array, or an owned copy when R handed over a
// different storage type (a view of a coerced temporary would dangle). Views
// are taken on the main thread at the .Call boundary, which also materialises
// any ALTREP vector there, so no worker thread calls into R; the array
// outlives the call. Copying a view copies a pointer, not the data, which is
// why the kernels use views rather than copies (see BigIRTOwnedVector in
// laplace_backend.cpp).
template <typename T>
struct BigIRTView {
  std::shared_ptr< std::vector<T> > own;
  const T* p = nullptr;
  std::size_t len = 0;
  int nr = 0, nc = 0;
  inline const T& operator[](std::size_t i) const { return p[i]; }
  inline const T& operator()(int i, int j) const {
    return p[static_cast<std::size_t>(i) + static_cast<std::size_t>(nr) * static_cast<std::size_t>(j)];
  }
  inline std::size_t count() const { return len; }
  inline int size() const { return static_cast<int>(len); }
};

template <typename T>
inline void bigirt_view_shape(BigIRTView<T>& o, SEXP x) {
  o.len = static_cast<std::size_t>(Rf_xlength(x));
  o.nr = Rf_isMatrix(x) ? Rf_nrows(x) : static_cast<int>(o.len);
  o.nc = Rf_isMatrix(x) ? Rf_ncols(x) : 1;
  if (o.nr == 0) o.nc = 0;
}

inline BigIRTView<double> bigirt_view_d(SEXP x) {
  BigIRTView<double> o;
  bigirt_view_shape(o, x);
  if (TYPEOF(x) == REALSXP) { if (o.len) o.p = REAL(x); }
  else {
    Rcpp::NumericVector r(x);
    o.own = std::make_shared< std::vector<double> >(r.begin(), r.end());
    o.p = o.own->data();
  }
  return o;
}

inline BigIRTView<int> bigirt_view_i(SEXP x) {
  BigIRTView<int> o;
  bigirt_view_shape(o, x);
  if (TYPEOF(x) == INTSXP) { if (o.len) o.p = INTEGER(x); }
  else if (TYPEOF(x) == LGLSXP) { if (o.len) o.p = LOGICAL(x); }
  else {
    Rcpp::IntegerVector r(x);
    o.own = std::make_shared< std::vector<int> >(r.begin(), r.end());
    o.p = o.own->data();
  }
  return o;
}

// The person index a kernel loops over: borrowed from the row context when
// the caller passes it (person_row_order, person_row_start; see
// bigirt_obsindex.h), built here otherwise -- for callers that subset the
// rows, such as the score contributions, and for direct calls.
template <typename IdVec>
inline void bigirt_obs_index(BigIRTObsIndex& ix, const IdVec& id, const int Nobs, const int N,
                             SEXP orderSEXP, SEXP startSEXP, const char* who) {
  if (!Rf_isNull(orderSEXP) && Rf_xlength(orderSEXP) > 0) {
    if (TYPEOF(orderSEXP) != INTSXP || Rf_isNull(startSEXP) || TYPEOF(startSEXP) != INTSXP)
      Rcpp::stop("%s: the person index must be two integer vectors.", who);
    if (!ix.borrow(id, Nobs, N, INTEGER(orderSEXP), static_cast<std::size_t>(Rf_xlength(orderSEXP)),
                   INTEGER(startSEXP), static_cast<std::size_t>(Rf_xlength(startSEXP))))
      Rcpp::stop("%s: the person index passed does not match these responses.", who);
    return;
  }
  if (!ix.build(id, Nobs, N)) Rcpp::stop("%s: id must be coded from 1 to Nsubs.", who);
}

#endif
