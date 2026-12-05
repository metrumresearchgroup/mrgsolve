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
 * delta_j = pert * max(|y_j|, floor_j). The unperturbed call is made last so
 * that any variables assigned in $ODE are left at their values for y.
 *
 * @param prob the odeproblem object
 * @param time the time passed to $ODE
 * @param y the state at which to evaluate the Jacobian
 * @param pert perturbation factor
 * @param floor smallest scale for each compartment's step (atol / rtol)
 * @param jac output; resized to neq x neq
 */
void ode_jacobian(odeproblem& prob, double time,
                  const std::vector<double>& y, const double pert,
                  const std::vector<double>& floor, arma::mat& jac) {

  const int neq = prob.neq();

  jac.set_size(neq, neq);

  std::vector<double> yp(y);
  std::vector<double> fp(neq, 0.0);
  std::vector<double> f0(neq, 0.0);
  std::vector<double> delta(neq, 0.0);

  for(int j = 0; j < neq; ++j) {
    const double yj = y[j];
    yp[j] = yj + pert * std::max(std::fabs(yj), floor[j]);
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
 * @param floor smallest scale for each compartment's step (atol / rtol)
 * @return list with the Jacobian matrix and the state it was evaluated at
 */
// [[Rcpp::export]]
Rcpp::List ODE_JACOBIAN(const Rcpp::List& funs,
                        const Rcpp::S4 mod,
                        const Rcpp::NumericVector& y,
                        const double time,
                        const Rcpp::NumericVector& eta,
                        const double pert,
                        const Rcpp::NumericVector& floor) {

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
  if(floor.size() != neq) {
    Rcpp::stop("[mrgsolve] floor must have one value per compartment.");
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
  const std::vector<double> fl = Rcpp::as<std::vector<double>>(floor);
  ode_jacobian(prob, time, prob.Y, pert, fl, jac);

  Rcpp::List ans;
  ans["jacobian"] = Rcpp::wrap(jac);
  ans["y"] = Rcpp::wrap(prob.Y);
  return ans;
}

/**
 * Jacobian eigen-analysis at many states.
 * 
 * Builds the odeproblem once and, for each row, sets parameters and ETAs, 
 * calls $MAIN with the row's state, computes the Jacobian, and summarizes 
 * its eigenvalues. $MAIN initial conditions are evaluated at the first row 
 * of each ID.
 * 
 * System columns: lambda_max, lambda_min, ratio, growth, osc, fast_cmt, 
 * fast_p. Compartment columns: row, cmt, self_rate, dom_rate, dom_p, fast_p, 
 * rank (1 = largest dom_rate in the row; ties get the smaller rank). 
 * Participation-based values are NA when the eigenvector matrix is singular 
 * (defective Jacobian).
 * 
 * @param funs a list of model function pointers
 * @param mod the model object
 * @param id ID for each row; rows for an ID must be contiguous
 * @param time time for each row
 * @param y states; one row per assessment, one column per compartment
 * @param param parameters; one row per assessment, one column per parameter
 * @param eta ETAs; one row per assessment, or zero columns
 * @param pert perturbation factor for the Jacobian
 * @param floor smallest scale for each compartment's step (atol / rtol)
 * @param zero_tol eigenvalues with |Re| at or below this are ignored for 
 * lambda_min
 * @param by_cmt if true, also return per-compartment results
 * @return list with matrices system and cmt
 */
// [[Rcpp::export]]
Rcpp::List ODE_STIFFNESS(const Rcpp::List& funs,
                         const Rcpp::S4 mod, 
                         const Rcpp::NumericVector& id,
                         const Rcpp::NumericVector& time,
                         const Rcpp::NumericMatrix& y,
                         const Rcpp::NumericMatrix& param,
                         const Rcpp::NumericMatrix& eta,
                         const double pert,
                         const Rcpp::NumericVector& floor,
                         const double zero_tol,
                         const bool by_cmt) {
  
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
  
  const int n = time.size();
  const int neq = prob.neq();
  const int npar = prob.npar();
  
  if(id.size() != n || y.nrow() != n || param.nrow() != n) {
    Rcpp::stop("[mrgsolve] id, time, y, and param must have the same number of rows.");  
  }
  if(y.ncol() != neq) {
    Rcpp::stop("[mrgsolve] y must have one column per compartment.");  
  }
  if(param.ncol() != npar) {
    Rcpp::stop("[mrgsolve] param must have one column per parameter.");  
  }
  if(floor.size() != neq) {
    Rcpp::stop("[mrgsolve] floor must have one value per compartment.");  
  }
  if(eta.ncol() > 0 && eta.nrow() != n) {
    Rcpp::stop("[mrgsolve] eta must have one row per assessment.");  
  }
  
  Rcpp::NumericMatrix sys(n, 7);
  std::fill(sys.begin(), sys.end(), NA_REAL);
  Rcpp::NumericMatrix cmt(by_cmt ? n * neq : 0, 7);
  std::fill(cmt.begin(), cmt.end(), NA_REAL);
  
  arma::mat jac;
  arma::cx_vec eigval;
  arma::cx_mat eigvec;
  arma::cx_mat w;
  arma::mat part(neq, neq);
  const std::vector<double> fl = Rcpp::as<std::vector<double>>(floor);
  
  prob.config_call();
  
  for(int r = 0; r < n; ++r) {
    
    if(r % 256 == 0) Rcpp::checkUserInterrupt();
    
    for(int k = 0; k < npar; ++k) {
      prob.param(k, param(r,k));  
    }
    for(int k = 0; k < eta.ncol(); ++k) {
      prob.eta(k, eta(r,k));  
    }
    
    const bool newid = (r == 0) || (id[r] != id[r-1]);
    if(newid) {
      prob.reset_newid(id[r]);
      if(r == 0) prob.newind(0);
      prob.init_call(time[r]);
    } else {
      prob.newind(2);  
    }
    
    for(int i = 0; i < neq; ++i) {
      prob.y(i, y(r,i));  
    }
    prob.init_call_record(time[r]);
    
    ode_jacobian(prob, time[r], prob.Y, pert, fl, jac);
    
    if(by_cmt) {
      for(int k = 0; k < neq; ++k) {
        const int row = r * neq + k;
        cmt(row, 0) = r + 1;
        cmt(row, 1) = k + 1;
        cmt(row, 2) = -jac(k,k);
      }
    }
    
    if(!jac.is_finite()) continue;
    if(!arma::eig_gen(eigval, eigvec, jac)) continue;
    
    const arma::vec re = arma::real(eigval);
    const arma::vec are = arma::abs(re);
    const arma::vec im = arma::abs(arma::imag(eigval));
    const arma::uword fast = are.index_max();
    
    sys(r, 0) = are(fast);
    const arma::vec nz = are.elem(arma::find(are > zero_tol));
    if(nz.n_elem > 0) {
      sys(r, 1) = nz.min();
      sys(r, 2) = are(fast) / nz.min();
    }
    sys(r, 3) = re.max();
    sys(r, 4) = im.max();
    
    // Participation factors need the left eigenvectors; skip when the 
    // eigenvector matrix is (nearly) singular
    if(arma::rcond(eigvec) < 1e-12) continue;
    if(!arma::inv(w, eigvec)) continue;
    for(int k = 0; k < neq; ++k) {
      for(int i = 0; i < neq; ++i) {
        part(k,i) = std::abs(w(i,k) * eigvec(k,i));
      }
    }
    
    // Normalized within the fastest mode
    const arma::vec pf = part.col(fast) / arma::accu(part.col(fast));
    sys(r, 5) = pf.index_max() + 1;
    sys(r, 6) = pf.max();
    
    if(!by_cmt) continue;
    
    // Normalized within each compartment
    for(int k = 0; k < neq; ++k) {
      const arma::rowvec pc = part.row(k) / arma::accu(part.row(k));
      const arma::uword dom = pc.index_max();
      const int row = r * neq + k;
      cmt(row, 3) = are(dom);
      cmt(row, 4) = pc(dom);
      cmt(row, 5) = pc(fast);
    }
    for(int k = 0; k < neq; ++k) {
      const int row = r * neq + k;
      int rank = 1;
      for(int j = 0; j < neq; ++j) {
        if(cmt(r * neq + j, 3) > cmt(row, 3)) ++rank;
      }
      cmt(row, 6) = rank;
    }
  }
  
  Rcpp::List ans;
  ans["system"] = sys;
  ans["cmt"] = cmt;
  return ans;
}
