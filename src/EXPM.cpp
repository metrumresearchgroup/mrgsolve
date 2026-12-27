// Copyright (C) 2013 - 2026  Metrum Research Group
//
// This file is part of mrgsolve.
//
// mrgsolve is free software: you can redistribute it and/or modify it
// under the terms of the GNU General Public License as published by
// the Free Software Foundation, either version 2 of the License, or
// (at your option) any later version.
//
// mrgsolve is distributed in the hope that it will be useful, but
// WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.
//
// You should have received a copy of the GNU General Public License
// along with mrgsolve.  If not, see <http://www.gnu.org/licenses/>.

#include "EXPM.h"
#include "odeproblem.h"
#include <algorithm>
#include <cmath>

EXPM::EXPM(int neq, bool use_eigen) :
  n(neq), use_eigen(use_eigen), candidate(n,n), input(n, arma::fill::zeros),
  next(n) {}

void EXPM::assemble(const odeproblem* prob, arma::mat& out) const {
  out.zeros(n, n);
  for(size_t i = 0; i < prob->Lin_from.size(); ++i) {
    const double rate = prob->pred[i];
    const int from = prob->Lin_from[i] - 1;
    const int to = prob->Lin_to[i] - 1;
    if(prob->Lin_accum[i]) {
      // accumulate(): the destination gains rate * source and the source is
      // unchanged; nothing accumulates while advancing to steady state
      if(!prob->ss_flag) out(to, from) += rate;
      continue;
    }
    out(from, from) -= rate;
    if(to >= 0) out(to, from) += rate;
  }
  // A compartment that is turned off keeps its amount: zero its row, as the
  // ODE solvers do by multiplying the derivative by On
  for(int i = 0; i < n; ++i) {
    if(prob->On[i] == 0) out.row(i).zeros();
  }
}

// Efficiency: the matrix and input are rebuilt at every advance, which costs
// far less than an advance; reuse of the transition and eigenbasis depends on
// exact comparison with the previous matrix and input.
void EXPM::prepare_system(const odeproblem* prob) {
  assemble(prob, candidate);
  const bool new_matrix = A.is_empty() ||
    !std::equal(candidate.begin(), candidate.end(), A.begin());
  if(new_matrix) {
    A = candidate;
    misses = 0;
    real.values.reset();
    complex_pair.values.reset();
    transition_dt = -1;
  }
  for(int i = 0; i < n; ++i) {
    const double rate = prob->R0[i] * prob->On[i];
    if(!std::isfinite(rate)) Rcpp::stop("[mrgsolve] non-finite input rate.");
    if(rate != input[i]) transition_dt = -1;
    input[i] = rate;
  }
}

namespace {
// Largest augmented matrix (n + 1) handled by expm_small(); it costs about
// 19 m^3 flops and beats arma::expmat only up to m ~ 9 (benchmarked: 3x faster
// at m = 3, even at m = 10, 2x slower at m = 16)
static const int EXPM_MAX = 9;

/// Multiply the column-major m-by-m matrices A and B into the separate buffer C.
static inline void matmul(const double* A, const double* B, double* C, int m) {
  for(int i = 0; i < m; ++i) {
    for(int j = 0; j < m; ++j) {
      double sum = 0.0;
      for(int l = 0; l < m; ++l) sum += B[i * m + l] * A[l * m + j];
      C[i * m + j] = sum;
    }
  }
}

/// Compute exp(X) for a column-major m-by-m matrix with m <= EXPM_MAX.
/// Write the result to E and return false if the computed input norm is non-finite.
//
// Accuracy: scale the 1-norm to at most 1/4 so a degree-12 Taylor polynomial
// has a small truncation error, then square to undo the scaling.
// Efficiency: evaluate the polynomial with Paterson-Stockmeyer grouping
// (6 matrix products for polynomial evaluation).
static bool expm_small(const double* X, const int m, double* E) {
  double B[4][EXPM_MAX * EXPM_MAX], P[EXPM_MAX * EXPM_MAX],
    Q[EXPM_MAX * EXPM_MAX], C[EXPM_MAX * EXPM_MAX];
  static const double c[13] = {
    1.0, 1.0, 1.0 / 2, 1.0 / 6, 1.0 / 24, 1.0 / 120, 1.0 / 720, 1.0 / 5040,
    1.0 / 40320, 1.0 / 362880, 1.0 / 3628800, 1.0 / 39916800, 1.0 / 479001600
  };
  const int mm = m * m;
  double nrm = 0.0;
  for(int j = 0; j < m; ++j) {
    double col = 0.0;
    for(int i = 0; i < m; ++i) col += std::fabs(X[j * m + i]);
    nrm = std::max(nrm, col);
  }
  if(!std::isfinite(nrm)) return false;
  int s = 0;
  double scale = 1.0;
  while(nrm * scale > 0.25) {
    scale *= 0.5;
    ++s;
  }
  // B[k] holds B^(k+1)
  for(int k = 0; k < mm; ++k) B[0][k] = X[k] * scale;
  matmul(B[0], B[0], B[1], m);
  matmul(B[1], B[0], B[2], m);
  matmul(B[2], B[0], B[3], m);

  // C_j = sum_{i<4} c[4j + i] B^i for j = 0, 1, 2; C_3 = c[12] I
  // P = ((C_3 B^4 + C_2) B^4 + C_1) B^4 + C_0
  for(int k = 0; k < mm; ++k) P[k] = 0.0;
  for(int i = 0; i < m; ++i) P[i * m + i] = c[12];
  for(int j = 2; j >= 0; --j) {
    matmul(P, B[3], Q, m);
    for(int k = 0; k < mm; ++k) {
      C[k] = c[4 * j + 1] * B[0][k] + c[4 * j + 2] * B[1][k] +
        c[4 * j + 3] * B[2][k];
    }
    for(int i = 0; i < m; ++i) C[i * m + i] += c[4 * j];
    for(int k = 0; k < mm; ++k) P[k] = Q[k] + C[k];
  }

  for(int r = 0; r < s; ++r) {
    matmul(P, P, Q, m);
    for(int k = 0; k < mm; ++k) P[k] = Q[k];
  }
  for(int k = 0; k < mm; ++k) E[k] = P[k];
  return true;
}

} // namespace

// Only use a well-conditioned eigenbasis. The direct exponential also
// handles defective systems and is the fallback if LAPACK fails.
template<typename T>
void EXPM::Eigen<T>::prepare(const arma::Col<T>& lambda, const arma::Mat<T>& V) {
  if(!arma::inv(inverse, V)) return;
  const double condition = arma::norm(V, 1) * arma::norm(inverse, 1);
  // Accuracy: bound the eigenbasis condition number to limit amplified rounding error.
  if(!std::isfinite(condition) || condition >= 1e3) return;
  vectors = V;
  modes.set_size(lambda.n_elem);
  decay.set_size(lambda.n_elem);
  response.set_size(lambda.n_elem);
  cached_dt = -1;
  values = lambda;
}

void EXPM::decompose() {
  arma::cx_vec lambda;
  arma::cx_mat V;
  if(!arma::eig_gen(lambda, V, A)) return;
  // Efficiency: use real arithmetic when the eigenvalues and vectors are real.
  if(arma::all(arma::imag(lambda) == 0.0) &&
     arma::all(arma::vectorise(arma::imag(V)) == 0.0)) {
    real.prepare(arma::real(lambda), arma::real(V));
  } else {
    complex_pair.prepare(lambda, V);
  }
}

/// Return (exp(z) - 1) / z for real z, using the limiting value 1 at zero.
static double phi1(double z) {
  // Accuracy: expm1 avoids cancellation in exp(z) - 1 near zero.
  return z == 0 ? 1 : std::expm1(z) / z;
}

/// Return (exp(z) - 1) / z for complex z, using its Taylor series near zero.
static arma::cx_double phi1(arma::cx_double z) {
  // Accuracy: the Taylor series avoids subtracting nearly equal values.
  if(std::abs(z) >= 0.1) return (std::exp(z) - 1.0) / z;
  arma::cx_double sum = 1;
  for(int k = 13; k >= 2; --k) sum = 1.0 + z * sum / double(k);
  return sum;
}

// In eigenvector coordinates each component solves x' = lambda*x + r.
template<typename T>
bool EXPM::Eigen<T>::advance(const double* y, const arma::vec& input,
                            double dt, arma::vec& next) {
  const int n = values.n_elem;
  // Efficiency: reuse the decay and response factors when dt repeats.
  // A changed input needs a new projection but uses the same factors.
  if(cached_dt != dt) {
    for(int i = 0; i < n; ++i) {
      const T z = values[i] * dt;
      decay[i] = std::exp(z);
      response[i] = dt * phi1(z);
    }
    cached_dt = dt;
  }
  for(int i = 0; i < n; ++i) {
    T x = 0, r = 0;
    for(int j = 0; j < n; ++j) {
      x += inverse(i,j) * y[j];
      r += inverse(i,j) * input[j];
    }
    modes[i] = decay[i] * x + response[i] * r;
  }
  for(int i = 0; i < n; ++i) {
    T sum = 0;
    double magnitude = 0;
    for(int j = 0; j < n; ++j) {
      const T term = vectors(i,j) * modes[j];
      magnitude += std::abs(std::real(term)) + std::abs(std::imag(term));
      sum += term;
    }
    // Accuracy: retry directly when large modal contributions nearly cancel.
    // The ratio below estimates cancellation at reconstruction only.
    next[i] = std::real(sum);
    if(!std::isfinite(magnitude) || magnitude > 1e4 * std::abs(next[i])) {
      return false;
    }
  }
  return true;
}

// For x' = A x + R, the last column of exp([A R; 0 0] dt) is the
// response to R. It is linear in R.
// Accuracy: normalize the input column and rescale the response afterward
// to avoid excessive scaling when input rates are large.
void EXPM::advance_direct(const double* y, double dt) {
  if(dt != transition_dt) {
    const double size = arma::norm(input, "inf");
    // Efficiency: only augment the matrix when there is a nonzero input.
    const int m = size > 0 ? n+1 : n;
    arma::mat X(m, m, arma::fill::zeros);
    X.submat(0, 0, n-1, n-1) = A * dt;
    if(size > 0) X.col(n).head(n) = input / size;
    transition.set_size(m,m);
    const bool ok = m <= EXPM_MAX ?
      expm_small(X.memptr(), m, transition.memptr()) : arma::expmat(transition, X);
    if(!ok) {
      Rcpp::stop("[mrgsolve] matrix exponential failed; check rate constants.");
    }
    if(size > 0) {
      transition.col(n).head(n) *= dt;
      transition.col(n).head(n) *= size;
    }
    if(!transition.is_finite()) {
      Rcpp::stop("[mrgsolve] non-finite matrix exponential for dt = %.6g; "
                 "check rates, inputs and interval length.", dt);
    }
    transition_dt = dt;
  }
  for(int i = 0; i < n; ++i) {
    double sum = transition.n_cols > A.n_cols ? transition(i,n) : 0;
    for(int j = 0; j < n; ++j) sum += transition(i,j) * y[j];
    next[i] = sum;
  }
}

void EXPM::update(odeproblem* prob, double tfrom, double tto) {
  // The flag slot follows the coefficients in pred: $MAIN sets it after writing
  // them, so zero means an early return skipped the update. odeproblem zeroes
  // it before each $MAIN call, as one call can feed several advances (ss).
  const size_t flag = prob->Lin_from.size();
  if(prob->pred.size() <= flag || prob->pred[flag] == 0) {
    Rcpp::stop("[mrgsolve] $MAIN returned before the $LINCMT rate constants "
               "were set; remove the early return.");
  }
  prepare_system(prob);
  const double dt = tto - tfrom;
  // Efficiency: prefer a cached direct transition and try decomposition only
  // on the third miss for a matrix to amortize its setup over repeated advances.
  constexpr int threshold = 3;
  const double* y = prob->Y.data();
  bool advanced = false;
  if(use_eigen && dt != transition_dt) {
    if(misses < threshold) {
      ++misses;
      if(misses == threshold) decompose();
    }
    if(!real.values.is_empty()) {
      advanced = real.advance(y, input, dt, next);
    } else if(!complex_pair.values.is_empty()) {
      advanced = complex_pair.advance(y, input, dt, next);
    }
  }
  if(!advanced) advance_direct(y, dt);
  if(!next.is_finite()) {
    Rcpp::stop("[mrgsolve] non-finite expm result; check rates and amounts.");
  }
  std::copy(next.begin(), next.end(), prob->Y.begin());
  prob->init_derivs(tto);
}
