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
 * @file TSIT5.h
 *
 * Explicit Runge-Kutta 5(4) pair of Tsitouras (2011) for non-stiff problems.
 * First same as last (FSAL), PI step size control, and a free 4th order
 * continuous extension so observation times do not limit the step size.
 */

#ifndef TSIT5_H
#define TSIT5_H

#include <vector>
#include "LSODA.h"

class TSIT5 {
public:
  TSIT5(int neq, const Rcpp::S4& mod);

  /**
   * Advance the system from tfrom to tout.
   *
   * @param f derivatives function (same as passed to LSODA)
   * @param y state; read when *istate is 1, always written with the state at
   *   tout
   * @param istate 1 means the state or the problem was changed outside the
   *   solver (restart); 2 means continue from the previous call. Set to 2 on
   *   return, or to a negative error code: -1 too much work, -2 step size
   *   underflow, -10 non-finite derivatives
   * @param land if true, end a step exactly at tout rather than stepping past
   *   it and interpolating; use when the state is about to be changed
   */
  void update(LSODA_ODE_SYSTEM_TYPE f, std::vector<double>& y, double tfrom,
              double tout, int* istate, bool land, dtype data);

  /// True if the last call to update() returned the state at the end of an 
  /// accepted step (not an interpolated state); then derivs() is f(tout, y) 
  bool landed() const {return landed_;}
  const double* derivs() const {return k7;}
  
  /// Running estimates from accepted, non-truncated steps, for choosing
  /// between solvers: the dominant eigenvalue of the Jacobian (from the last 
  /// two stages) and the step size the error control alone would allow
  bool have_stats() const {return nstats >= 5;}
  double rho() const {return rho_;}
  double hacc() const {return hacc_;}
  double stab_ratio() const {return hr_;} ///< EWMA of h * rho
  void clear_stats() {nstats = 0;}
  
  /// Start of a new individual: forget the step size
  void reset() {hnext = 0.0; have_step = false;}

  int Maxsteps;
  double Rtol;
  double Atol;
  int itol;

  long nst;  ///< accepted steps
  long nrej; ///< rejected steps
  long nfe;  ///< derivative evaluations

private:
  int n;
  std::vector<double> ws;
  double *k1, *k2, *k3, *k4, *k5, *k6, *k7, *ytmp, *ynew, *yc, *yold;
  std::vector<double> ylast; ///< state returned by the previous call
  std::vector<double> rtol_, atol_;
  double hmax, hmin;
  double t;     ///< end of the last accepted step
  double tn;    ///< start of the last accepted step
  double hlast; ///< size of the last accepted step
  double hnext; ///< size to attempt next
  double qold;
  bool have_step;
  bool fsal_pending;
  bool landed_;
  double rho_;
  double hacc_;
  double hr_;
  int nstats;

  double init_h(LSODA_ODE_SYSTEM_TYPE f, double tend, dtype data);
  void interp(double tout, double* y) const;
  void setup_tol_vectors(const Rcpp::S4& mod);

  double wt(int j, double a, double b) const {
    return atol_[j] + rtol_[j] * std::max(std::fabs(a), std::fabs(b));
  }
};

#endif
