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
 * @file VERN76.h
 *
 * Verner's explicit Runge-Kutta 7(6) pair for non-stiff problems. It is not 
 * first-same-as-last (10 derivative evaluations per step), and its dense
 * output needs 6 more evaluations, which are only computed for a step that is 
 * actually interpolated. Same interface and conventions as TSIT54.
 */

#ifndef VERN76_H
#define VERN76_H

#include <vector>
#include "LSODA.h"
#include "StiffDetect.h"

class VERN76 {
public:
  VERN76(int neq, const Rcpp::S4& mod);
  
  /**
   * Advance the system from tfrom to tout; see TSIT54::update(). Negative
   * istate codes: -1 too much work, -2 step size underflow, -10 non-finite
   * derivatives, -11 stiff (see stiffsteps).
   */
  void update(LSODA_ODE_SYSTEM_TYPE f, std::vector<double>& y, double tfrom,
              double tout, int* istate, bool land, dtype data);
  
  /// Start of a new individual: forget the step size
  void reset() {hnext = 0.0; have_step = false; stiff.reset();}
  
  int Maxsteps;
  double Rtol;
  double Atol;
  int itol;
  
  long nst;  ///< accepted steps
  long nrej; ///< rejected steps
  long nfe;  ///< derivative evaluations
  
private:
  int n;
  std::vector<double> K, ytmp, ynew, yc, yold;
  std::vector<double> ylast; ///< state returned by the previous call
  std::vector<double> rtol_, atol_;
  double hmax, hmin;
  double t;     ///< end of the last accepted step
  double tn;    ///< start of the last accepted step
  double hlast; ///< size of the last accepted step
  double hnext; ///< size to attempt next
  double qold;
  bool have_step;
  bool extras_ready;
  StiffDetect stiff;
  
  double* k(int i) {return &K[static_cast<size_t>(i - 1) * n];}
  double init_h(LSODA_ODE_SYSTEM_TYPE f, double tend, dtype data);
  void stage_arg(int i, double h, double* out);
  double attempt(LSODA_ODE_SYSTEM_TYPE f, double h, dtype data);
  void extras(LSODA_ODE_SYSTEM_TYPE f, dtype data);
  void interp(LSODA_ODE_SYSTEM_TYPE f, double tout, double* y, dtype data);
  void setup_tol_vectors(const Rcpp::S4& mod);
  
  double wt(int j, double a, double b) const {
    return atol_[j] + rtol_[j] * std::max(std::fabs(a), std::fabs(b));
  }
};

#endif
