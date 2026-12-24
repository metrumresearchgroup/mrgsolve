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

// General linear compartment solver for $LINCMT (ADVAN5).
#ifndef EXPM_H
#define EXPM_H

#include "RcppInclude.h"

class odeproblem;

class EXPM {
public:
  static constexpr int direct_advan = 105;
  EXPM(int neq, bool use_eigen);
  void update(odeproblem* prob, double tfrom, double tto);

private:
  const int n;
  const bool use_eigen;
  // The derivative function is A y + offset, before external infusions.
  arma::mat A, candidate;
  arma::vec offset, input, state, deriv, next;

  // Last transition, valid while A, total input and interval are unchanged.
  arma::mat transition;
  double transition_dt = -1;

  // Use the same calculation for real eigenvalues and conjugate pairs.
  template<typename T> struct Eigen {
    arma::Col<T> values, modes, decay, response;
    double cached_dt = -1;
    arma::Mat<T> vectors, inverse;
    void prepare(const arma::Col<T>& lambda, const arma::Mat<T>& V);
    bool advance(const double* y, const arma::vec& input, double dt, arma::vec& next);
  };
  Eigen<double> real;
  Eigen<arma::cx_double> complex_pair;
  int misses = 0;

  void decompose();
  void probe_system(odeproblem* prob, double time);
  void check_linear(odeproblem* prob, double time, double step);
  void advance_direct(const double* y, double dt);
};

#endif
