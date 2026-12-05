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
 * @file jacobian.cpp
 *
 */

#include <cmath>
#include <vector>
#include "RcppInclude.h"
#include "odeproblem.h"
#include "jacobian.h"

/**
 * Forward-difference Jacobian of the model ODE system at state y.
 *
 * Column j is (f(y + delta_j e_j) - f(y)) / delta_j, with
 * delta_j = pert * max(|y_j|, 1). The unperturbed call is made last so
 * that any variables assigned in $ODE are left at their values for y.
 *
 * @param prob the odeproblem object
 * @param time the time passed to $ODE
 * @param y the state at which to evaluate the Jacobian
 * @param pert perturbation factor
 * @param jac output; resized to neq x neq
 */
void ode_jacobian(odeproblem& prob, double time,
                  const std::vector<double>& y, const double pert,
                  arma::mat& jac) {

  const int neq = prob.neq();

  jac.set_size(neq, neq);

  std::vector<double> yp(y);
  std::vector<double> fp(neq, 0.0);
  std::vector<double> f0(neq, 0.0);
  std::vector<double> delta(neq, 0.0);

  for(int j = 0; j < neq; ++j) {
    const double yj = y[j];
    yp[j] = yj + pert * std::max(std::fabs(yj), 1.0);
    // Use the step that is actually representable
    delta[j] = yp[j] - yj;
    prob.call_derivs(&time, &yp[0], &fp[0]);
    for(int i = 0; i < neq; ++i) {
      jac(i,j) = fp[i];
    }
    yp[j] = yj;
  }

  prob.call_derivs(&time, &yp[0], &f0[0]);

  for(int j = 0; j < neq; ++j) {
    for(int i = 0; i < neq; ++i) {
      jac(i,j) = (jac(i,j) - f0[i]) / delta[j];
    }
  }
}

/**
 * Compute the Jacobian of the model ODE system at a single state.
 *
 * The odeproblem setup follows TOUCH_FUNS(): parameters come from the model
 * object, ETAs are zero unless passed in, and $MAIN is called before
 * evaluating the Jacobian.
 *
 * @param funs a list of model function pointers
 * @param mod the model object
 * @param y the state; if empty, initial conditions from the model are used
 * @param time the time passed to $MAIN and $ODE
 * @param eta ETA values to use in the model
 * @param pert perturbation factor
 * @return list with the Jacobian matrix and the state it was evaluated at
 */
// [[Rcpp::export]]
Rcpp::List ODE_JACOBIAN(const Rcpp::List& funs,
                        const Rcpp::S4 mod,
                        const Rcpp::NumericVector& y,
                        const double time,
                        const Rcpp::NumericVector& eta,
                        const double pert) {

  Rcpp::Environment envir = mod.slot("envir");
  Rcpp::S4 paramS4 = mod.slot("param");
  Rcpp::List lparam = paramS4.slot("data");
  Rcpp::S4 initS4 = mod.slot("init");
  Rcpp::List linit = initS4.slot("data");
  Rcpp::CharacterVector capture = mod.slot("capture");

  Rcpp::NumericVector init(linit.size());
  for(int i = 0; i < linit.size(); ++i) {
    init[i] = linit[i];
  }

  odeproblem prob(lparam, init, funs, capture.size());
  prob.omega(mod);
  prob.sigma(mod);
  prob.set_eta();
  prob.set_eps();
  prob.pass_envir(&envir);
  prob.newind(0);

  for(int i = 0; i < eta.size(); ++i) {
    prob.eta(i, eta[i]);
  }

  const int neq = prob.neq();

  if(y.size() > 0 && y.size() != neq) {
    Rcpp::stop("[mrgsolve] y must have one value per compartment.");
  }

  prob.config_call();
  prob.init_call(time);

  // Put the requested state in place and re-run $MAIN so it sees that state
  if(y.size() > 0) {
    for(int i = 0; i < neq; ++i) {
      prob.y(i, y[i]);
    }
    prob.newind(2);
    prob.init_call_record(time);
  }

  arma::mat jac;
  ode_jacobian(prob, time, prob.Y, pert, jac);

  Rcpp::List ans;
  ans["jacobian"] = Rcpp::wrap(jac);
  ans["y"] = Rcpp::wrap(prob.Y);
  return ans;
}
