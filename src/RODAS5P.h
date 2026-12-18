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
 * @file RODAS5P.h
 *
 * Rodas5P: L-stable Rosenbrock method of order 5(4) with 8 stages
 * (Steinebach, 2023) for stiff problems. One-step, so restarting at doses is
 * cheap. The Jacobian is computed by forward differences at every step.
 * Same interface and conventions as TSIT5.
 */

#ifndef RODAS5P_H
#define RODAS5P_H

#include <vector>
#include "LSODA.h"

class RODAS5P {
public:
  RODAS5P(int neq, const Rcpp::S4& mod);
  
  /**
   * Advance the system from tfrom to tout; see TSIT5::update(). Negative
   * istate codes: -1 too much work, -2 step size underflow, -10 non-finite
   * derivatives, -11 singular iteration matrix.
   */
  void update(LSODA_ODE_SYSTEM_TYPE f, std::vector<double>& y, double tfrom,
              double tout, int* istate, bool land, dtype data);
  
  /// Running estimates from accepted, non-truncated steps (see TSIT5): the
  /// largest Jacobian eigenvalue magnitude and the step size that the error 
  /// control alone would allow
  bool have_stats() const {return nstats >= 5;}
  double rho() const {return rho_;}
  double hacc() const {return hacc_;}
  void clear_stats() {nstats = 0;}
  
  /// Start of a new individual: forget the step size
  void reset() {hnext = 0.0; have_step = false;}
  
  int Maxsteps;
  double Rtol;
  double Atol;
  int itol;
  
  long nst;  ///< accepted steps
  long nrej; ///< rejected steps
  long nfe;  ///< derivative evaluations (including those for the Jacobian)
  long njac; ///< Jacobian evaluations
  
private:
  static const int S = 8; ///< stages
  int n;
  std::vector<double> W, J, K, kc;
  std::vector<double> yc, yold, ynew, ytmp, f0, ft, dT;
  std::vector<int> piv;
  std::vector<double> ylast; ///< state returned by the previous call
  std::vector<double> rtol_, atol_;
  double hmax, hmin;
  double t;     ///< end of the last accepted step
  double tn;    ///< start of the last accepted step
  double hlast; ///< size of the last accepted step
  double hnext; ///< size to attempt next
  double qold;
  bool have_step;
  double rho_;
  double hacc_;
  int nstats;
  
  double power_rho();
  double init_h(LSODA_ODE_SYSTEM_TYPE f, double tend, dtype data);
  void jacobian(LSODA_ODE_SYSTEM_TYPE f, dtype data);
  double attempt(LSODA_ODE_SYSTEM_TYPE f, double h, dtype data);
  void interp(double tout, double* y) const;
  void setup_tol_vectors(const Rcpp::S4& mod);
  
  double wt(int j, double a, double b) const {
    return atol_[j] + rtol_[j] * std::max(std::fabs(a), std::fabs(b));
  }
};

#endif
