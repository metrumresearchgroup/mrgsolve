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

/**
 * @file StiffDetect.h
 *
 * Stiffness detection for the explicit Runge-Kutta solvers (Hairer & Wanner,
 * Solving ODEs II, IV.2). Two stages of a step that are evaluated at the end
 * of the step, (ya, fa) and (yb, fb), give an estimate of the dominant 
 * eigenvalue of the Jacobian
 *
 *   rho = ||fb - fa|| / ||yb - ya||
 *
 * for free: the stages are already computed. An explicit method is stable
 * only when h * rho is below the boundary of its stability region on the
 * negative real axis. When the accepted steps sit at that boundary step 
 * after step, the step size is controlled by stability rather than accuracy,
 * which is what stiff means for these solvers.
 *
 * The norms are the weighted ones the error control uses (atol + rtol * |y|).
 * A fast mode that has decayed to the level of atol is invisible in an 
 * unweighted norm, but it still limits the step through stability.
 */

#ifndef STIFFDETECT_H
#define STIFFDETECT_H

#include <cmath>
#include <climits>
#include <Rcpp.h>

class StiffDetect {
public:
  /// limit: consecutive steps at the boundary that count as stiff (0 = off)
  /// bound: h * rho at which the step is at the stability boundary
  StiffDetect() : limit(0), bound(0.0), count(0) {}
  
  void configure(int limit_, double bound_) {
    limit = limit_;
    bound = bound_;
    count = 0;
  }
  
  /// Read stiffsteps from the model: a finite, non-negative whole number; 
  /// only the first value is used
  static int read_limit(SEXP x) {
    Rcpp::NumericVector xv(x);
    if(xv.size() < 1) Rcpp::stop("stiffsteps must be a number.");
    const double v = xv[0]; // first value if longer than one
    if(!std::isfinite(v) || v < 0 || v != std::floor(v) || v > INT_MAX) {
      Rcpp::stop("stiffsteps must be a non-negative whole number.");
    }
    return static_cast<int>(v);
  }
  
  bool on() const {return limit > 0;}
  
  /// Start of a new individual
  void reset() {count = 0;}
  
  /**
   * Estimate h * rho for a step attempt.
   * 
   * The norm is the weighted one that the error control uses, so a fast mode 
   * with a tiny amplitude (below atol) still shows up.
   * 
   * @param n number of states
   * @param h step size
   * @param fa, fb derivatives from the two stages
   * @param ya, yb states from the two stages
   * @param w function that gives the weight (tolerance) for state j
   */
  template<class W>
  void measure(int n, double h, const double* fa, const double* fb, 
               const double* ya, const double* yb, W w) {
    double num = 0.0, den = 0.0;
    for(int j = 0; j < n; ++j) {
      const double is = 1.0 / w(j);
      const double df = (fb[j] - fa[j]) * is;
      const double dy = (yb[j] - ya[j]) * is;
      num += df * df;
      den += dy * dy;
    }
    hrho = (den > 0.0) ? h * std::sqrt(num / den) : 0.0;
  }
  
  /// Add the step that was last measured, once it is accepted; returns true
  /// if the problem is stiff
  bool accept() {
    if(hrho > bound) {
      ++count;
    } else {
      count = 0;
    }
    return count >= limit;
  }
  
  double hrho = 0.0; ///< last estimate of h * rho
  
private:
  int limit;
  double bound;
  int count;
};

#endif
