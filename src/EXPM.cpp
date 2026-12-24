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


EXPM::EXPM(int neq) :
  n(neq), candidate(n,n), offset(n), input(n, arma::fill::zeros),
  state(n), deriv(n), next(n) {}

// Sample the derivative at a mixture of amounts to catch common nonlinear
// terms. This is a diagnostic, not a proof for arbitrary model code.
void EXPM::check_linear(odeproblem* prob, double time, double step) {
  for(int j = 0; j < n; ++j) state[j] = step * (1.5 + std::sqrt(j + 1.0));
  prob->call_derivs_no_infusion(&time, state.memptr(), deriv.memptr());
  for(int i = 0; i < n; ++i) {
    double expected = offset[i];
    double scale = std::abs(expected);
    for(int j = 0; j < n; ++j) {
      const double term = candidate(i,j) * state[j];
      expected += term;
      scale += std::abs(term);
    }
    if(!std::isfinite(scale) || !std::isfinite(deriv[i]) ||
       std::abs(deriv[i] - expected) > 1e-9 * scale) {
      Rcpp::stop("[mrgsolve] the model is not linear in the compartments; "
                 "the expm solver requires a linear system; use "
                 "solver = \"lsoda\" for this model.");
    }
  }
}

// Reconstruct every column on every advance, including at ID and SS changes.
// A unit perturbation can disappear in f(h e_j) - f(0) when f(0) is large.
// For affine systems choose a power of two well above the offset so that
// even small coefficients survive subtraction. Homogeneous systems use h=1.
void EXPM::probe_system(odeproblem* prob, double time) {
  state.zeros();
  prob->call_derivs_no_infusion(&time, state.memptr(), offset.memptr());
  if(!offset.is_finite()) Rcpp::stop("[mrgsolve] non-finite model input.");
  const double size = arma::norm(offset, "inf");
  double h = 1;
  if(size > 0) {
    const int exponent = std::min(std::ilogb(size) + 40, 960);
    h = std::ldexp(1.0, std::max(0, exponent));
  }
  for(int j = 0; j < n; ++j) {
    state[j] = h;
    prob->call_derivs_no_infusion(&time, state.memptr(), deriv.memptr());
    state[j] = 0;
    for(int i = 0; i < n; ++i) candidate(i,j) = (deriv[i] - offset[i]) / h;
  }
  if(A.is_empty() || !std::equal(candidate.begin(), candidate.end(), A.begin())) {
    check_linear(prob, time, 1);
    if(h != 1) check_linear(prob, time, h);
    A = candidate;
    last_dt = -1;
  }
  for(int i = 0; i < n; ++i) {
    const double rate = offset[i] + prob->R0[i] * prob->On[i];
    if(!std::isfinite(rate)) Rcpp::stop("[mrgsolve] non-finite input rate.");
    if(rate != input[i]) last_dt = -1;
    input[i] = rate;
  }
}

// For x' = A x + R, the last column of exp([A R; 0 0] dt) is the
// response to R. It is linear in R. Normalize that column before taking
// the exponential so that changing amount units cannot cause overscaling.
void EXPM::advance_direct(const double* y, double dt) {
  if(dt != last_dt) {
    arma::mat X(n+1, n+1, arma::fill::zeros);
    X.submat(0, 0, n-1, n-1) = A * dt;
    const double size = arma::norm(input, "inf");
    if(size > 0) X.col(n).head(n) = input / size;
    if(!arma::expmat(transition, X)) {
      Rcpp::stop("[mrgsolve] matrix exponential failed; check rate constants.");
    }
    transition.col(n).head(n) *= size * dt;
    last_dt = dt;
  }
  for(int i = 0; i < n; ++i) {
    double sum = transition(i,n);
    for(int j = 0; j < n; ++j) sum += transition(i,j) * y[j];
    next[i] = sum;
  }
}

void EXPM::update(odeproblem* prob, double tfrom, double tto) {
  probe_system(prob, tfrom);
  advance_direct(prob->Y.data(), tto - tfrom);
  if(!next.is_finite()) {
    Rcpp::stop("[mrgsolve] non-finite expm result; check rates and amounts.");
  }
  std::copy(next.begin(), next.end(), prob->Y.begin());
  prob->init_derivs(tto);
}
