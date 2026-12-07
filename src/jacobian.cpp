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

/**
 * Forward-difference Jacobian of the model ODE system at state y.
 *
 * Column j is (f(y + delta_j e_j) - f(y)) / delta_j, with
 * delta_j = pert * max(|y_j|, floor_j). The unperturbed call is made last so
 * that any variables assigned in $ODE are left at their values for y.
 *
 * Steps:
 *  1. Size jac to neq x neq and copy y into the work vector yp.
 *  2. For each compartment j:
 *     a. Bump yp[j] to y[j] + pert * max(|y[j]|, floor[j]).
 *     b. Record the step actually taken, delta[j] = yp[j] - y[j]; after
 *        rounding this can differ slightly from the requested step.
 *     c. Call $ODE at yp and store the derivatives f(yp) in column j of jac.
 *     d. Put yp[j] back to y[j], so only one compartment is perturbed at
 *        a time.
 *  3. Call $ODE once more at the unperturbed state to get f0 = f(y).
 *  4. Finish each column: jac(i,j) = (f_i(yp) - f0[i]) / delta[j], so
 *     jac(i,j) approximates d f_i / d y_j.
 *
 * @param prob the odeproblem object
 * @param time the time passed to $ODE
 * @param y the state at which to evaluate the Jacobian
 * @param pert perturbation factor
 * @param floor smallest scale for each compartment's step (atol / rtol)
 * @param jac output; resized to neq x neq
 */
static void ode_jacobian(odeproblem& prob, double time,
                         const std::vector<double>& y, const double pert,
                         const std::vector<double>& floor, arma::mat& jac) {

  const int neq = prob.neq();

  jac.set_size(neq, neq);

  // Perturbed state; starts as a copy of y, one element is bumped at a time
  std::vector<double> yp(y);
  // Derivatives at the perturbed state
  std::vector<double> fp(neq, 0.0);
  // Derivatives at the unperturbed state y
  std::vector<double> f0(neq, 0.0);
  // Actual step taken for each compartment
  std::vector<double> delta(neq, 0.0);

  // Perturb one compartment at a time; store f(yp) in column j of jac and
  // restore yp[j] before moving to the next compartment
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

  // jac holds f(yp) for each perturbed column; subtract f(y) and divide by
  // the step to get the forward difference d f_i / d y_j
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
 * object, ETAs are zero, and $MAIN is called before evaluating the Jacobian.
 *
 * @param funs a list of model function pointers
 * @param mod the model object
 * @param y the state; if empty, initial conditions from the model are used
 * @param time the time passed to $MAIN and $ODE
 * @param pert perturbation factor
 * @param floor smallest scale for each compartment's step (atol / rtol)
 * @return list with the Jacobian matrix and the state it was evaluated at
 */
// [[Rcpp::export]]
Rcpp::List ODE_JACOBIAN(const Rcpp::List& funs,
                        const Rcpp::S4 mod,
                        const Rcpp::NumericVector& y,
                        const double time,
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

  // neq x neq Jacobian at the requested state
  arma::mat jac;
  // Per-compartment floor for the perturbation size
  const std::vector<double> fl = Rcpp::as<std::vector<double>>(floor);
  ode_jacobian(prob, time, prob.Y, pert, fl, jac);

  Rcpp::List ans;
  ans["jacobian"] = Rcpp::wrap(jac);
  ans["y"] = Rcpp::wrap(prob.Y);
  return ans;
}

/**
 * Jacobian eigen-analysis at many states of a single individual.
 * 
 * Builds the odeproblem once with parameters from the model and ETAs at 
 * zero and, for each row, calls $MAIN with the row's state, computes the 
 * Jacobian, and summarizes its eigenvalues. $MAIN initial conditions are 
 * evaluated at the first row.
 * 
 * System columns: lambda_max, lambda_min, ratio, growth, osc, fast_cmt, 
 * fast_p. Compartment columns: row, cmt, self_rate, dom_rate, dom_p, fast_p, 
 * rank (1 = largest dom_rate in the row; ties get the smaller rank). 
 * Eigenvalue columns: row, mode (1 = largest |Re|), re, im, cmt, p (the 
 * compartment most involved in the mode and its share). Participation-based 
 * values are NA when the eigenvector matrix is singular (defective 
 * Jacobian).
 * 
 * @param funs a list of model function pointers
 * @param mod the model object
 * @param time time for each row
 * @param y states; one row per assessment, one column per compartment
 * @param pert perturbation factor for the Jacobian
 * @param floor smallest scale for each compartment's step (atol / rtol)
 * @param zero_tol eigenvalues with |Re| at or below this are ignored for 
 * lambda_min
 * @return list with matrices system, cmt, and eigen
 */
// [[Rcpp::export]]
Rcpp::List ODE_STIFFNESS(const Rcpp::List& funs,
                         const Rcpp::S4 mod, 
                         const Rcpp::NumericVector& time,
                         const Rcpp::NumericMatrix& y,
                         const double pert,
                         const Rcpp::NumericVector& floor,
                         const double zero_tol) {
  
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
  
  const int n = time.size();
  const int neq = prob.neq();
  
  if(n == 0) {
    Rcpp::stop("[mrgsolve] at least one time is required.");  
  }
  if(y.nrow() != n) {
    Rcpp::stop("[mrgsolve] time and y must have the same number of rows.");  
  }
  if(y.ncol() != neq) {
    Rcpp::stop("[mrgsolve] y must have one column per compartment.");  
  }
  if(floor.size() != neq) {
    Rcpp::stop("[mrgsolve] floor must have one value per compartment.");  
  }
  
  // Column layout for the output matrices; names are attached as colnames
  // and used for indexing on the R side

  // System summary: one row per input row (eigenvalue extremes, stiffness
  // ratio, and the compartment behind the fastest mode)
  enum { S_LMAX, S_LMIN, S_RATIO, S_GROWTH, S_OSC, S_FCMT, S_FP, S_N };
  Rcpp::NumericMatrix sys(n, S_N);
  std::fill(sys.begin(), sys.end(), NA_REAL);
  Rcpp::colnames(sys) = Rcpp::CharacterVector::create(
    "lambda_max", "lambda_min", "ratio", "growth", "osc", "fast_cmt", "fast_p"
  );

  // Per compartment: one row per input row x compartment (self rate, dominant
  // mode's rate and share, fastest mode's share, rank by time scale)
  enum { C_ROW, C_CMT, C_SELF, C_DRATE, C_DP, C_FP, C_RANK, C_N };
  Rcpp::NumericMatrix cmt(n * neq, C_N);
  std::fill(cmt.begin(), cmt.end(), NA_REAL);
  Rcpp::colnames(cmt) = Rcpp::CharacterVector::create(
    "row", "cmt", "self_rate", "dom_rate", "dom_p", "fast_p", "rank"
  );

  // Per mode: one row per input row x eigenvalue, fastest to slowest (real
  // and imaginary parts, and the compartment that mostly makes up the mode)
  enum { E_ROW, E_MODE, E_RE, E_IM, E_CMT, E_P, E_N };
  Rcpp::NumericMatrix eig(n * neq, E_N);
  std::fill(eig.begin(), eig.end(), NA_REAL);
  Rcpp::colnames(eig) = Rcpp::CharacterVector::create(
    "row", "mode", "re", "im", "cmt", "p"
  );
  
  // Work objects, reused across rows
  // neq x neq Jacobian at the current row
  arma::mat jac;
  // Eigenvalues of jac (one per mode)
  arma::cx_vec eigval;
  // Right eigenvectors; column i goes with eigval(i)
  arma::cx_mat eigvec;
  // Inverse of eigvec; row i is the left eigenvector for mode i
  arma::cx_mat w;
  // Participation factors: part(k,i) = |w(i,k) * eigvec(k,i)|, i.e.
  // compartment k's share in mode i (unnormalized)
  arma::mat part(neq, neq);
  // Per-compartment floor for the perturbation size
  const std::vector<double> fl = Rcpp::as<std::vector<double>>(floor);
  
  prob.config_call();
  prob.init_call(time[0]);
  
  for(int r = 0; r < n; ++r) {
    
    if(r % 256 == 0) Rcpp::checkUserInterrupt();
    
    prob.newind(2);
    for(int i = 0; i < neq; ++i) {
      prob.y(i, y(r,i));  
    }
    prob.init_call_record(time[r]);
    
    ode_jacobian(prob, time[r], prob.Y, pert, fl, jac);

    // Fill the index columns and each compartment's self rate (-J[k,k]); done
    // before the checks below so skipped rows still have them (rest stays NA)
    for(int k = 0; k < neq; ++k) {
      const int row = r * neq + k;
      cmt(row, C_ROW) = r + 1;
      cmt(row, C_CMT) = k + 1;
      cmt(row, C_SELF) = -jac(k,k);
      eig(row, E_ROW) = r + 1;
      eig(row, E_MODE) = k + 1;
    }
    
    if(!jac.is_finite()) continue;
    if(!arma::eig_gen(eigval, eigvec, jac)) continue;
    
    // Real part of each eigenvalue (signed; > 0 means growth)
    const arma::vec re = arma::real(eigval);
    // |real part|: the rate of each mode, used to rank fast vs slow
    const arma::vec are = arma::abs(re);
    // |imaginary part|: oscillation frequency of each mode
    const arma::vec im = arma::abs(arma::imag(eigval));
    // Index (in eigval order) of the fastest mode
    const arma::uword fast = are.index_max();
    
    // Modes from fastest to slowest
    const arma::uvec order = arma::stable_sort_index(are, "descend");
    for(int m = 0; m < neq; ++m) {
      const int row = r * neq + m;
      eig(row, E_RE) = re(order(m));
      eig(row, E_IM) = std::imag(eigval(order(m)));
    }

    // System summary; lambda_min and ratio skip modes with |Re| <= zero_tol
    sys(r, S_LMAX) = are(fast);
    const arma::vec nz = are.elem(arma::find(are > zero_tol));
    if(nz.n_elem > 0) {
      sys(r, S_LMIN) = nz.min();
      sys(r, S_RATIO) = are(fast) / nz.min();
    }
    sys(r, S_GROWTH) = re.max();
    sys(r, S_OSC) = im.max();
    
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
    sys(r, S_FCMT) = pf.index_max() + 1;
    sys(r, S_FP) = pf.max();
    
    // Normalized within each mode
    for(int m = 0; m < neq; ++m) {
      const arma::vec pm = part.col(order(m)) / arma::accu(part.col(order(m)));
      const int row = r * neq + m;
      eig(row, E_CMT) = pm.index_max() + 1;
      eig(row, E_P) = pm.max();
    }
    
    // Normalized within each compartment
    for(int k = 0; k < neq; ++k) {
      const arma::rowvec pc = part.row(k) / arma::accu(part.row(k));
      const arma::uword dom = pc.index_max();
      const int row = r * neq + k;
      cmt(row, C_DRATE) = are(dom);
      cmt(row, C_DP) = pc(dom);
      cmt(row, C_FP) = pc(fast);
    }

    // Rank compartments by dom_rate (1 = fastest; ties share a rank)
    for(int k = 0; k < neq; ++k) {
      const int row = r * neq + k;
      int rank = 1;
      for(int j = 0; j < neq; ++j) {
        if(cmt(r * neq + j, C_DRATE) > cmt(row, C_DRATE)) ++rank;
      }
      cmt(row, C_RANK) = rank;
    }
  }
  
  Rcpp::List ans;
  ans["system"] = sys;
  ans["cmt"] = cmt;
  ans["eigen"] = eig;
  return ans;
}
