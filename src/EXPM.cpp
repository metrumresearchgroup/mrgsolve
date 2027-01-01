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
#include <limits>

EXPM::EXPM(int neq, bool use_eigen) :
  n(neq), use_eigen(use_eigen), candidate(n,n), offset(n, arma::fill::zeros), input(n, arma::fill::zeros),
  state(n), next(n) {}

/// Report a non-finite derivative probe, with step giving the amount scale.
static void nonfinite_probe(double step) {
  Rcpp::stop("[mrgsolve] non-finite derivative probe at amount scale %.6g; "
             "check rates, inputs and units.", step);
}

// For f(y) = A y + b, the zero probe gives b and (f(h e_j) - b) / h
// gives column j of A. Probe on every advance so that the matrix reflects
// the current model, including subject, event and steady-state changes.
// Keep engine-managed infusions out of the probes and add them to b
// afterward, so infusion changes alone leave the reconstructed A intact.
void EXPM::probe_system(odeproblem* prob, double time) {
  state.zeros();
  prob->call_derivs_no_infusion(&time, state.memptr(), offset.memptr());
  if(!offset.is_finite()) Rcpp::stop("[mrgsolve] non-finite model input.");
  const double size = arma::norm(offset, "inf");
  double h = 1;
  if(size > 0) {
    // Choose h from the scale of the largest offset to reduce rounding
    // loss when recovering small coefficients. Use a power of two for
    // binary scaling. Clamp the exponent to limit the probe size and leave
    // some room for multiplication by the rates. The scale is a heuristic.
    using limits = std::numeric_limits<double>;
    const int exponent = std::min(std::ilogb(size) + limits::digits,
                                  limits::max_exponent - limits::digits);
    h = std::ldexp(1.0, std::max(0, exponent));
  }
  for(int j = 0; j < n; ++j) {
    // Write the derivative output into the matrix column and rescale in place.
    double* column = candidate.colptr(j);
    state[j] = h;
    prob->call_derivs_no_infusion(&time, state.memptr(), column);
    state[j] = 0;
    for(int i = 0; i < n; ++i) column[i] = (column[i] - offset[i]) / h;
  }
  const bool new_matrix = A.is_empty() ||
    !std::equal(candidate.begin(), candidate.end(), A.begin());
  if(!candidate.is_finite()) nonfinite_probe(h);
  if(new_matrix) {
    A = candidate;
    misses = 0;
    real.values.reset();
    complex_pair.values.reset();
    transition_dt = -1;
  }
  for(int i = 0; i < n; ++i) {
    const double rate = offset[i] + prob->R0[i] * prob->On[i];
    if(!std::isfinite(rate)) Rcpp::stop("[mrgsolve] non-finite input rate.");
    if(rate != input[i]) transition_dt = -1;
    input[i] = rate;
  }
}

namespace {
// Use the stack-buffer kernel for small matrices where it can avoid the
// overhead of the general Armadillo routine. The cutoff applies to the
// matrix being exponentiated, including any extra dimension for forcing.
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
// (5 matrix products for polynomial evaluation).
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
  // C_3 is a scaled identity, so its product with B^4 is a scalar multiply.
  for(int k = 0; k < mm; ++k) Q[k] = c[12] * B[3][k];
  for(int j = 2; j >= 0; --j) {
    for(int k = 0; k < mm; ++k) {
      C[k] = c[4 * j + 1] * B[0][k] + c[4 * j + 2] * B[1][k] +
        c[4 * j + 3] * B[2][k];
    }
    for(int i = 0; i < m; ++i) C[i * m + i] += c[4 * j];
    for(int k = 0; k < mm; ++k) P[k] = Q[k] + C[k];
    if(j > 0) matmul(P, B[3], Q, m);
  }

  for(int r = 0; r < s; ++r) {
    matmul(P, P, Q, m);
    for(int k = 0; k < mm; ++k) P[k] = Q[k];
  }
  for(int k = 0; k < mm; ++k) E[k] = P[k];
  return true;
}

} // namespace

// Use an eigenbasis only if inversion succeeds and the estimated
// 1-norm condition number is below 1000. The direct exponential can also
// handle matrices without a usable eigenbasis, including defective matrices.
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
    // This heuristic covers the final reconstruction. Error from the
    // decomposition or the earlier projections can still dominate a
    // small compartment amount.
    next[i] = std::real(sum);
    if(!std::isfinite(magnitude) || magnitude > 1e4 * std::abs(next[i])) {
      return false;
    }
  }
  return true;
}

// The standard homogeneous advance is exp(A * dt) * x. For x' = A x + R,
// the block exponential exp([A R; 0 0] * dt) gives exp(A * dt) in its
// top-left block and the additive response to R at the top of its last
// column. This also works when A is singular.
// The response is linear in the added column. Use R / norm(R, inf) in
// the column and restore dt and norm(R, inf) afterward. This keeps the
// forcing column from driving extra scaling and squaring when rates are large.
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
  probe_system(prob, tfrom);
  const double dt = tto - tfrom;
  // Prefer a direct cache hit. For expm, try decomposition once on the
  // third cache miss with the current matrix so it has a chance to pay
  // off across repeated advances. expm_full always uses the direct path.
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
