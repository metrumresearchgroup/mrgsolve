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

  /// Allocate workspace for neq compartments. use_eigen allows eigen propagation.
  EXPM(int neq, bool use_eigen);

  /// Advance the compartment amounts in prob from tfrom to tto and refresh derivatives.
  void update(odeproblem* prob, double tfrom, double tto);

private:
  const int n;
  const bool use_eigen;
  // The derivative function is A y + input, where input is the infusion rates.
  arma::mat A, candidate;
  arma::vec input, next;

  // Last transition, valid while A, total input and interval are unchanged.
  arma::mat transition;
  double transition_dt = -1;

  // Use the same calculation for real eigenvalues and conjugate pairs.
  template<typename T> struct Eigen {
    arma::Col<T> values, modes, decay, response;
    double cached_dt = -1;
    arma::Mat<T> vectors, inverse;

    /// Store eigenvalues lambda and the corresponding eigenvector columns of V
    /// if the basis is well conditioned, and invalidate the cached interval factors.
    void prepare(const arma::Col<T>& lambda, const arma::Mat<T>& V);

    /// Advance initial amounts y under constant input rates for an interval dt.
    /// Write the result to next. Return false if reconstruction needs a direct retry.
    bool advance(const double* y, const arma::vec& input, double dt, arma::vec& next);
  };
  Eigen<double> real;
  Eigen<arma::cx_double> complex_pair;
  int misses = 0;

  /// Try to prepare a real or complex eigendecomposition of the current matrix A.
  void decompose();

  /// Build A from the rate constants in prob->pred and the rate table
  /// (Lin_from, Lin_to): each rate leaves its source and enters its destination; an accumulate() scale
  /// only adds to the destination (and is zero while advancing to steady state).
  /// Rows of compartments that are turned off are zero.
  void assemble(const odeproblem* prob, arma::mat& out) const;

  /// Assemble A and the infusion input rates for this advance. Reset the caches
  /// that depend on them when they change.
  void prepare_system(const odeproblem* prob);

  /// Advance initial amounts y by dt using A and the total input rates.
  /// Reuse or compute the direct transition and write the result to next.
  void advance_direct(const double* y, double dt);
};

#endif
