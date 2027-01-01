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
 * @file RKControl.h
 *
 * Step size rules shared by the explicit Runge-Kutta solvers (TSIT54 and 
 * VERN76). Stage calculations, exponents, endpoint reuse and interpolation 
 * stay with each method.
 */

#ifndef RKCONTROL_H
#define RKCONTROL_H

#include <algorithm>
#include <cmath>
#include <limits>
#include <string>
#include <vector>
#include <Rcpp.h>

namespace rkcontrol {

/// Reject negative step bounds and tolerances, and conflicting step bounds
inline void check_settings(const char* name, double hmax, double hmin,
                           const std::vector<double>& rtol, 
                           const std::vector<double>& atol, int n) {
  const std::string who = std::string("[") + name + "] ";
  if(hmax < 0) Rcpp::stop(who + "hmax must be non-negative.");
  if(hmin < 0) Rcpp::stop(who + "hmin must be non-negative.");
  if(hmax > 0 && hmin > hmax) Rcpp::stop(who + "hmin must not exceed hmax.");
  for(int j = 0; j < n; ++j) {
    if(!(rtol[j] >= 0)) Rcpp::stop(who + "rtol must be non-negative.");
    if(!(atol[j] >= 0)) Rcpp::stop(who + "atol must be non-negative.");
  }
}

/**
 * Apply hmax and, when landing on tout is required, cut the step short.
 * `landing` is set when the step ends exactly at tout; `truncated` when the 
 * step was shortened for tout at all.
 */
inline double clip_step(double h, double hmax, double hmin, bool land, 
                        double rem, bool& truncated, bool& landing) {
  truncated = false;
  landing = false;
  if(hmax > 0) h = std::min(h, hmax);
  if(land) {
    // A remainder shorter than hmin is also a landing step: the minimum step 
    // would pass tout
    if(rem <= std::max(h, hmin)) {
      h = rem;
      truncated = true;
      landing = true;
    } else if(rem < 2 * h) {
      h = 0.5 * rem; // avoid a tiny last step
      truncated = true;
    }
  }
  return h;
}

/**
 * Enforce the minimum step before an attempt. A short step is raised to hmin 
 * once; a landing step may stay shorter than hmin because raising it would 
 * step past tout, where the state is about to be changed. Returns false when
 * the step cannot be taken (underflow or non-finite).
 */
inline bool min_step(double& h, double t, double hmin, bool landing, 
                     bool nonfinite, bool& tried_min) {
  if(h < hmin && !landing && !tried_min && !nonfinite && std::isfinite(h)) {
    h = hmin;
    tried_min = true;
  }
  return std::isfinite(h) && t + h != t && (h >= hmin || landing);
}

/**
 * End time of a step attempt. The duration h is rounded to what the clock can 
 * represent at t; after a rejection the new end must be strictly earlier than 
 * the rejected one (tfail), or rounding could repeat the same attempt forever. 
 * The step cannot be taken if the result is not later than t.
 */
inline double step_end(double t, double h, bool landing, double tout, 
                       double tfail) {
  double tnew = landing ? tout : t + h;
  if(tnew >= tfail) tnew = std::nextafter(tfail, t);
  return tnew;
}

/// PI step size factor (h_new = h / q); alpha and beta are already divided by 
/// the error order
inline double pi_factor(double err, double qold, double alpha, double beta) {
  const double q = std::pow(std::max(err, 1e-10), alpha) / std::pow(qold, beta);
  return std::min(5.0, std::max(0.1, q / 0.9));
}

} // namespace rkcontrol

#endif
