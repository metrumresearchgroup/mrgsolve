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
 * 
 * @file odeproblem.cpp
 * 
 */

#include <cmath>
#include <cstring>
#include <vector>
#include "RcppInclude.h"
#include "odeproblem.h"
#include "mrgsolve.h"
#include "SolverSet.h"

static Rcpp::NumericMatrix OMEGADEF(1,1);
static arma::mat OMGADEF(1,1,arma::fill::zeros);

void dosimeta(void* prob_) {
  odeproblem* prob = reinterpret_cast<odeproblem*>(prob_);
  arma::mat eta = prob->mv_omega(1);
  for(unsigned int i = 0; i < eta.n_cols; ++i) {
    prob->eta(i, eta(0,i)); 
  }
}

void dosimeps(void* prob_) {
  odeproblem* prob = reinterpret_cast<odeproblem*>(prob_);
  arma::mat eps = prob->mv_sigma(1);
  for(unsigned int i = 0; i < eps.n_cols; ++i) {
    prob->eps(i, eps(0,i)); 
  }
}

odeproblem::odeproblem(Rcpp::List param,
                       Rcpp::NumericVector init,
                       Rcpp::List funs,
                       int n_capture_) {
  
  Npar = int(param.size());
  Neq = int(init.size());
  
  Istate = 1;
  
  Advan = 13;
  Solvers = nullptr;
  
  Param.assign(Npar,0.0);
  Y.assign(Neq,0.0);
  Yout.assign(Neq+1,0.0);
  Ydot.assign(Neq,0.0);
  Init_value.assign(Neq,0.0);
  Init_dummy.assign(Neq,0.0);
  R0.assign(Neq,0.0);
  infusion_count.assign(Neq,0);
  R.assign(Neq,0.0);
  D.assign(Neq,0.0);
  F.assign(Neq,1.0);
  Alag.assign(Neq,0.0);
  
  On.assign(Neq,1);
  
  d.evid = 0;
  d.newind = 0;
  d.time = 0.0;
  d.itlast = 0.0;
  d.id = 1.0;
  d.EPS.assign(50,0.0);
  d.ETA.assign(50,0.0);
  d.SIGMA.assign(5,0.0);
  d.CFONSTOP = false;
  d.SYSTEMOFF = 0;
  d.cmt = 0;
  d.amt = 0;
  
  Do_Init_Calc = true;
  ss_fixed = false;
  ss_n = 500;
  ss_flag = false;
  system_at_ss = false;
  ssRtol = 0;
  ssAtol = 0;
  interrupt = -1;
  check_modeled_infusions = true;
  
  pred.assign(7,0.0);
  
  for(int i=0; i < Npar; ++i) Param[i] =       double(param[i]);
  for(int i=0; i < Neq;  ++i) Init_value[i] =  double(init[i]);
  
  *reinterpret_cast<void**>(&Inits)  = R_ExternalPtrAddr(funs["main"]);
  *reinterpret_cast<void**>(&Table)  = R_ExternalPtrAddr(funs["table"]);
  *reinterpret_cast<void**>(&Event)  = R_ExternalPtrAddr(funs["event"]);
  *reinterpret_cast<void**>(&Derivs) = R_ExternalPtrAddr(funs["ode"]);
  *reinterpret_cast<void**>(&Config) = R_ExternalPtrAddr(funs["config"]);
  
  Capture.assign(n_capture_,0.0);
  
  simeta = mrgsolve::resim(&dosimeta,reinterpret_cast<void*>(this));
  simeps = mrgsolve::resim(&dosimeps,reinterpret_cast<void*>(this));
}

//! Get the bioavailability from $MAIN
double odeproblem::fbio(unsigned int pos) {
  return Neq==0 ? 1.0 : F[pos];
}

//! Get the lag time from $MAIN
double odeproblem::alag(int pos){
  return Neq==0 ? 0.0 : Alag[pos];
}

//! Get the modeled infusion duration from $MAIN
double odeproblem::dur(unsigned int pos) {
  return Neq==0 ? 0.0 : D[pos];
}

//! Get the modeled infusion rate from $MAIN
double odeproblem::rate(unsigned int pos) {
  return Neq==0 ? 0.0 : R[pos];
}

//! Get the functioning infusion rate
double odeproblem::rate0(unsigned int pos) {
  return Neq==0 ? 0.0 : R0[pos];
}

//! set number of <code>ETAs</code> in the model
void odeproblem::set_eta() {
  if(neta() > 25) d.ETA.assign(neta(),0.0);
}

//! set number of <code>EPSs</code> in the model
void odeproblem::set_eps() {
  if(neps() > 25) d.EPS.assign(neps(),0.0);
}

void odeproblem::tol(double atol, double rtol) {
  Atol = atol;
  Rtol = rtol;
}

/** 
 * Assigns values to both the compartment and the 
 * vector of initial conditions.
 * 
 * @param pos the compartment number (C++ indexing)
 * @param value the value for the compartment
 * 
 */
void odeproblem::y_init(int pos, double value) {
  Y[pos] = value;
  Init_value[pos] = value;
  Init_dummy[pos] = value;
}

void odeproblem::y_init(Rcpp::NumericVector init) {
  for(int i = 0; i < Neq; ++i) {
    Y[i] = init[i];
    Init_value[i] = init[i];
    Init_dummy[i] = init[i];
  }
}

//! add <code>value</code> to compartment <code>pos</code>
void odeproblem::y_add(const unsigned int pos, const double& value) {
  Y[pos] = Y[pos] + value; 
}

/** Derivative function that gets called by the solver. 
 * 
 * @param neq number of equations
 * @param t solver time
 * @param y current state
 * @param ydot left hand side of differential equations
 * @param prob an odeproblem object
 */
void main_derivs(double t, double *y, double *ydot, odeproblem *data) {
  data->call_derivs(&t,y,ydot);  
}

void odeproblem::call_derivs(double *t, double *y, double *ydot) {
  Derivs(t,y,ydot,Init_value,Param,ss_flag);
  for(int i = 0; i < Neq; ++i) {
    ydot[i] = (ydot[i] + R0[i])*On[i];
  }
}

void odeproblem::init_derivs(double time) {
  this->call_derivs(&time,&Y[0],&Yout[1]);  
}

void odeproblem::set_d(rec_ptr this_rec) {
  d.time = this_rec->time();
  d.cmt = this_rec->cmt();
  d.evid = this_rec->evid();
  d.amt = this_rec->amt();
}

/**
 * Call <code>$MAIN</code> to get the initial conditions.
 * 
 * @param time the time to assume for the calculation
 */
void odeproblem::init_call(const double& time) {
  
  d.time = time;
  
  if(Do_Init_Calc) {
    Inits(Init_value,Y,Param,F,Alag,R,D,d,pred,simeta);
    for(int i=0; i < Neq; ++i) {
      Y[i] = Init_value[i];
      Init_dummy[i] = Init_value[i];
    }
  } else {
    for(int i=0; i < Neq; ++i) {
      Init_dummy[i] = Init_value[i];
    }
    Inits(Init_dummy,Y,Param,F,Alag,R,D,d,pred,simeta);
  }
}


/**
 * Call <code>$MAIN</code> with the dummy initial condition vector.
 * 
 * @param time the time to assume when making the call.
 */
void odeproblem::init_call_record(const double& time) {
  d.time = time;
  Inits(Init_dummy,Y,Param,F,Alag,R,D,d,pred,simeta);
}

//! Call <code>$TABLE</code> function.
void odeproblem::table_call() {
  Table(Init_value,Y,Param,F,Alag,R,D,d,pred,Capture,simeta,simeps);  
}

//! Call <code>$EVENT</code> function.
void odeproblem::event_call() {
  Event(Init_value,Y,Param,F,Alag,R,D,d,pred,Capture,simeta,simeps);  
}

//! Call <code>$PREAMBLE</code> function.
void odeproblem::config_call() {
  Config(d,Param,Neq,Npar,check_modeled_infusions);
}

//! Reset all infusion rates.
void odeproblem::rate_reset() {
  for(int i = 0; i < Neq; ++i) {
    R0[i] = 0.0;
    infusion_count[i] = 0;
  }
}

void odeproblem::rate_main(rec_ptr rec, int cmtn) {
  if(rec->rate()==-2) {
    rec->rate(rec->amt() * rec->fn() / this->dur(cmtn));
    return;
  }
  if(rec->rate()==-1) {
    rec->rate(this->rate(cmtn));
  }
}

void odeproblem::check_data_rate(rec_ptr rec, int cmtn) {
  if(rec->rate()==-1 && this->rate(cmtn)<=0) {
    throw Rcpp::exception(
        tfm::format(
          "[mrgsolve] modeled infusion rate R_CMT or Rn must be "
          "positive when dosing record RATE is set to -1."
        ).c_str(),
        false
    );  
  }
  if(rec->rate()==-2 && this->dur(cmtn)<=0) {
    throw Rcpp::exception(
        tfm::format(
          "[mrgsolve] modeled infusion duration D_CMT or Dn must be "
          "positive when dosing record RATE is set to -2."
        ).c_str(),
        false
    );
  }
}

void odeproblem::check_modeled_rate(rec_ptr rec) {
  if(!check_modeled_infusions) return;
  if(rec->is_lagged()) return;
  if(rec->is_phantom()) return;
  if(rec->is_dose() && rec->rate() != -1) {
    Rcpp::warning(
      "[mrgsolve] RATE is not -1 on a dosing record with modeled infusion "
      "rate; either set the modeled rate to zero or use the "
      "`@!check_modeled_infusions` block option for $MAIN/$PK to silence this "
      "warning."
    );
  }
}

void odeproblem::check_modeled_dur(rec_ptr rec) {
  if(!check_modeled_infusions) return;
  if(rec->is_lagged()) return;
  if(rec->is_phantom()) return;
  if(rec->is_dose() && rec->rate() != -2) {
    Rcpp::warning(
      "[mrgsolve] RATE is not -2 on a dosing record with modeled infusion "
      "duration; either set the modeled duration to zero or use the "
      "`@!check_modeled_infusions` block option for $MAIN/$PK to silence this "
      "warning."
    );
  }
}

//! Reset <code>odeproblem</code> object for new individual.
void odeproblem::reset_newid(const double id_) {
  
  for(int i = 0; i < Neq; ++i) {
    R0[i] = 0.0;
    R[i] = 0.0;
    D[i] = 0.0;
    infusion_count[i] = 0;
    On[i] = 1;
    F[i] = 1.0;
    Alag[i] = 0;
  }
  
  d.newind = 1;
  d.time = 0.0;
  
  d.SYSTEMOFF=0;
  this->lsoda_init();
  this->solver_newid();
  d.id = id_;
}

void odeproblem::rate_add(const unsigned int pos, const double& value) {
  ++infusion_count[pos];
  R0[pos] = R0[pos] + value;
}

void odeproblem::rate_bump(const unsigned int pos, const double& value) {
  R0[pos] = R0[pos] + value;
}

void odeproblem::rate_rm(const unsigned int pos, const double& value) {
  if(infusion_count[pos] <= 0){
    infusion_count[pos] = 0;
    R0[pos] = 0.0;
    return;
  } else {
    --infusion_count[pos];
    R0[pos] = R0[pos] - value;
    if(R0[pos] < 0.0) R0[pos] = 0.0;
  }
}

void odeproblem::on(const unsigned short int eq_n) {
  On[eq_n] = 1;
}

void odeproblem::off(const unsigned short int eq_n) {
  On[eq_n] = 0;
  this->y(eq_n,0.0);
}

void odeproblem::solver_newid() {
  if(Solvers != nullptr) Solvers->newid();
}

// Advance with one of the explicit Runge-Kutta solvers (tsit54, vern76)
template<class S>
static void advance_rk(odeproblem* prob, S* s, const char* name, 
                       std::vector<double>& y, int& istate, double tfrom, 
                       double tto, bool land) {
  s->update(main_derivs, y, tfrom, tto, &istate, land, prob);
  if(istate < 0) {
    negative_istate_solver(name, istate, s->Maxsteps, s->Rtol, s->Atol, s->itol);
  }
}

void odeproblem::advance(double tfrom, double tto, bool land) {
  
  if(Neq == 0) return;
  
  if(tfrom==tto) {
    this->init_derivs(tto);
    return;
  }

  if(is_ode() && Solvers == nullptr) {
    Rcpp::stop("[mrgsolve] solvers have not been set up.");
  }
  
  switch(Advan) {
  case 1: case 2:
    this->advan2(tfrom,tto);
    return;
  case 3: case 4:
    this->advan4(tfrom,tto);
    return;
  case 11: case 12:
    this->advan11(tfrom,tto);
    return;
  case 14:
    this->advan_expm(tfrom,tto);
    return;
  case 13: {
    LSODA* ls = Solvers->lsoda.get();
    ls->lsoda_update(main_derivs,Neq,Y,Yout,&tfrom,tto,&Istate,this);
    if(Istate < 0) {
      negative_istate(Istate, ls->Maxsteps, ls->Rtol, ls->Atol, ls->itol);  
    }
    this->init_derivs(tto);
    return;
  }
  case 54: {
    TSIT54* ts = Solvers->tsit54.get();
    advance_rk(this, ts, "tsit", Y, Istate, tfrom, tto, land);
    if(ts->landed()) {
      // The last stage of the step is f(tto, Y), exactly what init_derivs
      // computes, so skip the extra call to the model
      std::copy(ts->derivs(), ts->derivs() + Neq, Yout.begin() + 1);
    } else {
      this->init_derivs(tto);
    }
    return;
  }
  case 76:
    advance_rk(this, Solvers->vern76.get(), "vern", Y, Istate, tfrom, tto, land);
    this->init_derivs(tto);
    return;
  default:
    Rcpp::stop("[mrgsolve] advan has invalid value.");
  }
}

// Largest augmented matrix (n + 1) handled by expm_small(); it costs about
// 19 m^3 flops and beats arma::expmat only up to m ~ 9 (benchmarked: 3x faster
// at m = 3, even at m = 10, 2x slower at m = 16)
static const int EXPM_MAX = 9;

// C = A * B for row-major m x m matrices
static inline void matmul(const double* A, const double* B, double* C, int m) {
  for(int i = 0; i < m; ++i) {
    for(int j = 0; j < m; ++j) {
      double sum = 0.0;
      for(int l = 0; l < m; ++l) sum += A[i * m + l] * B[l * m + j];
      C[i * m + j] = sum;
    }
  }
}

// E = exp(X) for a row-major m x m matrix with m <= EXPM_MAX. Scale so that 
// the 1-norm is at most 1/4, sum the Taylor series (degree 12; truncation 
// error ~1e-18) with the Paterson-Stockmeyer scheme (powers B^2..B^4, then 
// Horner in B^4: 6 matrix products rather than 12), then square back up. 
// Returns false if X has non-finite elements.
static bool expm_small(const double* X, const int m, double* E) {
  double B[4][EXPM_MAX * EXPM_MAX], P[EXPM_MAX * EXPM_MAX], 
    Q[EXPM_MAX * EXPM_MAX], C[EXPM_MAX * EXPM_MAX];
  static const double c[13] = {
    1.0, 1.0, 1.0 / 2, 1.0 / 6, 1.0 / 24, 1.0 / 120, 1.0 / 720, 1.0 / 5040, 
    1.0 / 40320, 1.0 / 362880, 1.0 / 3628800, 1.0 / 39916800, 1.0 / 479001600
  };
  const int mm = m * m;
  double nrm = 0.0;
  for(int j = 0; j < m; ++j) {
    double col = 0.0;
    for(int i = 0; i < m; ++i) col += std::fabs(X[i * m + j]);
    nrm = std::max(nrm, col);
  }
  if(!std::isfinite(nrm)) return false;
  int s = 0;
  double scale = 1.0;
  while(nrm * scale > 0.25 && s < 1000) {
    scale *= 0.5;
    ++s;
  }
  // B[k] holds B^(k+1)
  for(int k = 0; k < mm; ++k) B[0][k] = X[k] * scale;
  matmul(B[0], B[0], B[1], m);
  matmul(B[1], B[0], B[2], m);
  matmul(B[2], B[0], B[3], m);
  
  // C_j = sum_{i<4} c[4j + i] B^i for j = 0, 1, 2; C_3 = c[12] I
  // P = ((C_3 B^4 + C_2) B^4 + C_1) B^4 + C_0
  for(int k = 0; k < mm; ++k) P[k] = 0.0;
  for(int i = 0; i < m; ++i) P[i * m + i] = c[12];
  for(int j = 2; j >= 0; --j) {
    matmul(P, B[3], Q, m);
    for(int k = 0; k < mm; ++k) {
      C[k] = c[4 * j + 1] * B[0][k] + c[4 * j + 2] * B[1][k] + 
        c[4 * j + 3] * B[2][k];
    }
    for(int i = 0; i < m; ++i) C[i * m + i] += c[4 * j];
    for(int k = 0; k < mm; ++k) P[k] = Q[k] + C[k];
  }
  
  for(int r = 0; r < s; ++r) {
    matmul(P, P, Q, m);
    for(int k = 0; k < mm; ++k) P[k] = Q[k];
  }
  for(int k = 0; k < mm; ++k) E[k] = P[k];
  return std::isfinite(P[0]);
}

// (exp(z) - 1) / z
static inline double phi1(const double z) {
  return z == 0.0 ? 1.0 : std::expm1(z) / z;
}

static inline std::complex<double> phi1(const std::complex<double> z) {
  if(std::abs(z) < 0.1) {
    std::complex<double> term = 1.0, sum = 1.0;
    for(int k = 2; k < 14; ++k) {
      term *= z / (double)k;
      sum += term;
    }
    return sum;
  }
  return (std::exp(z) - 1.0) / z;
}

// Advances after a matrix is probed before it is decomposed. The decomposition
// costs about 6 advances with the matrix exponential, so waiting avoids a loss
// for individuals with only a few records; benchmarked: decomposing at once is
// best from ~10 records per ID, 2-3x worse at 2-4 records
static const int EIG_AFTER = 3;
// Smallest reciprocal condition number of the eigenvector matrix we accept; 
// error in the solution is about 1e-16 / rcond. Defective or nearly defective 
// matrices (e.g., ka = k10) fail this and use the matrix exponential.
static const double EIG_MIN_RCOND = 1e-6;

/**
 * Advance a linear system, dxdt = A y + R, with the matrix exponential.
 * 
 * A and Rm (the part of R from the model code) are found by evaluating the 
 * $ODE function: Rm = f(0) - R0 and column j of A is f(e_j) - f(0). The
 * infusion rate R0 is added back at each advance. The system must be linear
 * in y.
 *
 * The probed matrix is kept and checked at every advance with one evaluation
 * of the $ODE function at a fixed vector: if f(v) - R0 still equals A v + Rm
 * the matrix has not changed (covariates, parameters, On/Off) and the probe is
 * skipped; otherwise the matrix is probed again. The same check verifies 
 * linearity when a matrix is probed. 
 *
 * Once a matrix has been used for several advances it is decomposed 
 * (A = V L V^-1) so an advance is a few small matrix-vector products (real 
 * arithmetic when the eigenvalues are real); if the decomposition is not well 
 * conditioned the matrix exponential of the augmented matrix [A R; 0 0] * dt
 * is used, and the last one is reused when both the matrix and dt are the 
 * same.
 */
void odeproblem::advan_expm(const double& tfrom, const double& tto) {
  const int n = Neq;
  const int m = n + 1;
  const double dt = tto - tfrom;
  double t = tfrom;
  expm_work.resize(5 * n);
  double* y = expm_work.data();
  double* f0 = y + n;
  double* f = f0 + n;
  double* v = f + n;   // test vector
  double* w = v + n;
  for(int i = 0; i < n; ++i) v[i] = 3.1 + 0.7 * i; // away from the unit vectors
  
  // Does f(v) - R0 match the stored matrix?
  auto matches = [&](const double* M) {
    this->call_derivs(&t, v, f);
    for(int i = 0; i < n; ++i) {
      double expect = M[i * m + n];
      for(int j = 0; j < n; ++j) expect += M[i * m + j] * v[j];
      const double got = f[i] - R0[i] * On[i];
      if(!(std::fabs(got - expect) <= 1e-9 * std::max(1.0, std::fabs(expect)))) {
        return false;
      }
    }
    return true;
  };
  
  if(expm_M.size() != (size_t)(m * m) || !matches(expm_M.data())) {
    expm_M.assign(m * m, 0.0);
    double* M = expm_M.data();
    for(int i = 0; i < n; ++i) y[i] = 0.0;
    this->call_derivs(&t, y, f0);
    for(int j = 0; j < n; ++j) {
      y[j] = 1.0;
      this->call_derivs(&t, y, f);
      y[j] = 0.0;
      for(int i = 0; i < n; ++i) M[i * m + j] = f[i] - f0[i];
    }
    for(int i = 0; i < n; ++i) M[i * m + n] = f0[i] - R0[i] * On[i];
    if(!matches(M)) {
      expm_M.clear();
      Rcpp::stop("[mrgsolve] the model is not linear in the compartments; "
                   "k2expm can only be used with linear systems.");
    }
    expm_uses = 0;
    eig_tried = false;
    eig_ok = false;
    eig_w.clear();
    expm_dt = -1.0;
  }
  ++expm_uses;
  const double* M = expm_M.data();
  
  if(!eig_tried && expm_uses > EIG_AFTER) {
    eig_tried = true;
    arma::mat A(n, n);
    for(int i = 0; i < n; ++i) {
      for(int j = 0; j < n; ++j) A(i, j) = M[i * m + j];
    }
    arma::cx_vec lam;
    arma::cx_mat V, Vi;
    bool ok = A.is_finite() && arma::eig_gen(lam, V, A);
    ok = ok && arma::inv(Vi, V) && arma::rcond(V) > EIG_MIN_RCOND;
    if(ok) {
      eig_real = arma::all(arma::imag(lam) == 0.0) && 
        arma::all(arma::vectorise(arma::imag(V)) == 0.0);
      if(eig_real) {
        eig_lr.resize(n);
        eig_Vr.resize(n * n);
        eig_Vir.resize(n * n);
        for(int i = 0; i < n; ++i) {
          eig_lr[i] = lam[i].real();
          for(int j = 0; j < n; ++j) {
            eig_Vr[i * n + j] = V(i, j).real();
            eig_Vir[i * n + j] = Vi(i, j).real();
          }
        }
      } else {
        eig_lam.assign(lam.begin(), lam.end());
        eig_V.resize(n * n);
        eig_Vi.resize(n * n);
        for(int i = 0; i < n; ++i) {
          for(int j = 0; j < n; ++j) {
            eig_V[i * n + j] = V(i, j);
            eig_Vi[i * n + j] = Vi(i, j);
          }
        }
      }
    }
    eig_ok = ok;
  }
  
  if(eig_ok) {
    // y(dt) = V (e^{L dt} c + dt phi1(L dt) d), c = V^-1 y, d = V^-1 R; d 
    // only changes when an infusion starts or stops
    for(int i = 0; i < n; ++i) w[i] = M[i * m + n] + R0[i] * On[i];
    const bool same_w = eig_w.size() == (size_t)n && 
      std::memcmp(eig_w.data(), w, n * sizeof(double)) == 0;
    if(eig_real) {
      if(!same_w) {
        eig_dr.resize(n);
        for(int k = 0; k < n; ++k) {
          double dk = 0.0;
          for(int j = 0; j < n; ++j) dk += eig_Vir[k * n + j] * w[j];
          eig_dr[k] = dk;
        }
        eig_w.assign(w, w + n);
      }
      eig_outr.resize(n);
      for(int k = 0; k < n; ++k) {
        double ck = 0.0;
        for(int j = 0; j < n; ++j) ck += eig_Vir[k * n + j] * Y[j];
        const double z = eig_lr[k] * dt;
        eig_outr[k] = std::exp(z) * ck + dt * phi1(z) * eig_dr[k];
      }
      for(int i = 0; i < n; ++i) {
        double sum = 0.0;
        for(int k = 0; k < n; ++k) sum += eig_Vr[i * n + k] * eig_outr[k];
        f[i] = sum;
      }
    } else {
      typedef std::complex<double> cd;
      if(!same_w) {
        eig_d.resize(n);
        for(int k = 0; k < n; ++k) {
          cd dk = 0.0;
          for(int j = 0; j < n; ++j) dk += eig_Vi[k * n + j] * w[j];
          eig_d[k] = dk;
        }
        eig_w.assign(w, w + n);
      }
      eig_out.resize(n);
      for(int k = 0; k < n; ++k) {
        cd ck = 0.0;
        for(int j = 0; j < n; ++j) ck += eig_Vi[k * n + j] * Y[j];
        const cd z = eig_lam[k] * dt;
        eig_out[k] = std::exp(z) * ck + dt * phi1(z) * eig_d[k];
      }
      for(int i = 0; i < n; ++i) {
        cd sum = 0.0;
        for(int k = 0; k < n; ++k) sum += eig_V[i * n + k] * eig_out[k];
        f[i] = sum.real();
      }
    }
    for(int i = 0; i < n; ++i) Y[i] = f[i];
    this->init_derivs(tto);
    return;
  }
  
  // Matrix exponential of [A R; 0 0] * dt; reused if matrix and dt are the same
  expm_X.assign(M, M + m * m);
  double* X = expm_X.data();
  for(int i = 0; i < n; ++i) X[i * m + n] += R0[i] * On[i];
  const bool hit = expm_dt == dt && expm_key.size() == (size_t)(m * m) && 
    std::memcmp(expm_key.data(), X, m * m * sizeof(double)) == 0;
  if(!hit) {
    expm_E.resize(m * m);
    bool ok = false;
    if(m <= EXPM_MAX) {
      double Z[EXPM_MAX * EXPM_MAX];
      for(int k = 0; k < m * m; ++k) Z[k] = X[k] * dt;
      ok = expm_small(Z, m, expm_E.data());
    } else {
      arma::mat A(m, m), E;
      for(int i = 0; i < m; ++i) {
        for(int j = 0; j < m; ++j) A(i, j) = X[i * m + j] * dt;
      }
      ok = arma::expmat(E, A);
      if(ok) {
        for(int i = 0; i < m; ++i) {
          for(int j = 0; j < m; ++j) expm_E[i * m + j] = E(i, j);
        }
      }
    }
    if(!ok) {
      expm_dt = -1.0;
      Rcpp::stop("[mrgsolve] matrix exponential failed; check rate constants.");
    }
    expm_key = expm_X;
    expm_dt = dt;
  }
  const double* E = expm_E.data();
  for(int i = 0; i < n; ++i) {
    double sum = E[i * m + n];
    for(int j = 0; j < n; ++j) sum += E[i * m + j] * Y[j];
    f[i] = sum;
  }
  for(int i = 0; i < n; ++i) Y[i] = f[i];
  this->init_derivs(tto);
}

void odeproblem::advan2(const double& tfrom, const double& tto) {
  
  
  double dt = tto-tfrom;
  
  if(MRGSOLVE_GET_PRED_CL <= 0) {
    Rcpp::stop("pred_CL has a 0 or negative value.");
  }
  if(MRGSOLVE_GET_PRED_VC <= 0) {
    Rcpp::stop("pred_VC has a 0 or negative value.");
  }
  
  double k10 = MRGSOLVE_GET_PRED_K10;
  double ka =  MRGSOLVE_GET_PRED_KA;
  
  if(k10 <= 0) Rcpp::stop("k10 has a 0 or negative value");
  
  // Going for the simpler method; using epsilon of ~  100 * DBL_EPSILON
  // https://randomascii.wordpress.com/2012/02/25/comparing-floating-point-numbers-2012-edition/
  if(std::fabs(ka-k10) < 2.22e-14) {
    Rcpp::stop("k10 is too close to ka for analytical solution to one-compartment model.");
  }
  
  //a and alpha are private members
  alpha[0] = k10;
  alpha[1] = ka;
  
  a[0] = ka/(ka-alpha[0]);
  a[1] = -a[0];
  
  double init0 = 0, init1 = 0;
  int eqoffset = 0;
  
  if(Neq==1) {
    init0 = 0;
    init1 = this->y(0);
    eqoffset = 1;
  }
  if(Neq==2) {
    init0 = this->y(0);
    init1 = this->y(1);
  }
  
  
  double pred0 = 0, pred1 = 0;
  
  if(Neq ==2) {
    if((init0!=0) || (R0[0]!=0)) {
      
      pred0 = init0*exp(-ka*dt);//+ R0[0]*(1-exp(-ka*dt))/ka;
      
      if(ka > 0) { // new
        pred0 += R0[0]*(1.0-exp(-ka*dt))/ka; // new
        pred1 +=
          PolyExp(dt,init0,0.0  ,0.0,0.0,false,a,alpha,2) +
          PolyExp(dt,0.0  ,R0[0],dt ,0.0,false,a,alpha,2);
      } else {
        pred0 += R0[0]*dt; // new
      }
    }
  }
  
  if((init1!=0) || (R0[1-eqoffset]!=0)) {
    a[0] = 1;
    pred1 +=
      PolyExp(dt,init1,0.0  ,0.0,0.0,false,a,alpha,1) +
      PolyExp(dt,0.0  ,R0[1-eqoffset],dt ,0.0,false,a,alpha,1);
  }
  
  if(Neq==2) {
    this->y(0,pred0);
    this->y(1,pred1);
  }
  if(Neq==1) {
    this->y(0,pred1);
  }
}


void odeproblem::advan4(const double& tfrom, const double& tto) {
  
  double dt = tto - tfrom;
  
  // Make sure parameters are valid
  if (MRGSOLVE_GET_PRED_VC <=  0) Rcpp::stop("pred_VC has a 0 or negative  value.");
  if (MRGSOLVE_GET_PRED_VP <=  0) Rcpp::stop("pred_VP has a 0 or negative  value.");
  if (MRGSOLVE_GET_PRED_Q  <   0) Rcpp::stop("pred_Q has a  negative  value.");
  if (MRGSOLVE_GET_PRED_CL <=  0) Rcpp::stop("pred_CL has a 0 or negative  value.");
  
  double ka =  MRGSOLVE_GET_PRED_KA;
  double k10 = MRGSOLVE_GET_PRED_K10;
  double k12 = MRGSOLVE_GET_PRED_K12;
  double k21 = MRGSOLVE_GET_PRED_K21;
  
  double ksum = k10+k12+k21;
  
  double init0 = 0, init1 = 0, init2 = 0,  pred0 = 0, pred1 = 0, pred2 = 0;
  
  int eqoffset = 0;
  
  if(Neq == 2) {
    init0 = 0; init1 = this->y(0); init2 = this->y(1);
    eqoffset = 1;
  }
  if(Neq ==3) {
    init0 = this->y(0); init1 = this->y(1); init2 = this->y(2);
  }
  
  //a and alpha are private members
  
  alpha[0] = (ksum + sqrt(ksum*ksum-4.0*k10*k21))/2.0;
  alpha[1] = (ksum - sqrt(ksum*ksum-4.0*k10*k21))/2.0;
  alpha[2] = ka;
  
  if(Neq==3) { // only do the absorption compartment if we have 3
    if((init0 != 0) || (R0[0] != 0)) {
      
      pred0 = init0*exp(-ka*dt);// + R0[0]*(1.0-exp(-ka*dt))/ka;
      
      a[0] = ka*(k21-alpha[0])/((ka-alpha[0])*(alpha[1]-alpha[0]));
      a[1] = ka*(k21-alpha[1])/((ka-alpha[1])*(alpha[0]-alpha[1]));
      a[2] = -(a[0]+a[1]);
      
      if(ka > 0) {  // new
        pred0 += R0[0]*(1.0-exp(-ka*dt))/ka; // new
        pred1 +=
          PolyExp(dt,init0,0,0,0,false,a,alpha,3) +
          PolyExp(dt,0,R0[0],dt,0,false,a,alpha,3);
        
        a[0] = ka * k12/((ka-alpha[0])*(alpha[1]-alpha[0]));
        a[1] = ka * k12/((ka-alpha[1])*(alpha[0]-alpha[1]));
        a[2] = -(a[0] + a[1]);
        
        pred2 +=
          PolyExp(dt,init0,0,0,0,false,a,alpha,3) +
          PolyExp(dt,0,R0[0],dt,0,false,a,alpha,3);
      } else {
        pred0 += R0[0]*dt; // new
      }
    }
  }
  
  if((init1 != 0) || (R0[1-eqoffset] != 0)) {
    
    a[0] = (k21 - alpha[0])/(alpha[1]-alpha[0]) ;
    a[1] = (k21 - alpha[1])/(alpha[0]-alpha[1]) ;
    
    pred1 +=
      PolyExp(dt,init1,0,0,0,false,a,alpha,2) +
      PolyExp(dt,0,R0[1-eqoffset],dt,0,false,a,alpha,2);
    
    a[0] = k12/(alpha[1]-alpha[0]) ;
    a[1] = -a[0];
    
    pred2 +=
      PolyExp(dt,init1,0,0,0,false,a,alpha,2) +
      PolyExp(dt,0,R0[1-eqoffset],dt,0,false,a,alpha,2);
  }
  
  if((init2 != 0) || (R0[2-eqoffset] != 0)) {
    
    a[0] = k21/(alpha[1]-alpha[0]);
    a[1] = -a[0];
    
    pred1 +=
      PolyExp(dt,init2,0,0,0,false,a,alpha,2) +
      PolyExp(dt,0,R0[2-eqoffset],dt,0,false,a,alpha,2);
    
    a[0] = (k10 + k12 - alpha[0])/(alpha[1]-alpha[0]);
    a[1] = (k10 + k12 - alpha[1])/(alpha[0]-alpha[1]);
    
    pred2 +=
      PolyExp(dt,init2,0,0,0,false,a,alpha,2) +
      PolyExp(dt,0,R0[2-eqoffset],dt,0,false,a,alpha,2);
  }
  
  if(Neq ==2) {
    this->y(0,pred1);
    this->y(1,pred2);
  }
  if(Neq ==3) {
    this->y(0,pred0);
    this->y(1,pred1);
    this->y(2,pred2);
  }
}


void odeproblem::advan11(const double& tfrom, const double& tto) {

  double dt = tto - tfrom;

  if(MRGSOLVE_GET_PRED_CL  <= 0) Rcpp::stop("pred_CL has a 0 or negative value.");
  if(MRGSOLVE_GET_PRED_VC  <= 0) Rcpp::stop("pred_VC has a 0 or negative value.");
  if(MRGSOLVE_GET_PRED_VP  <= 0) Rcpp::stop("pred_VP has a 0 or negative value.");
  if(MRGSOLVE_GET_PRED_VP2 <= 0) Rcpp::stop("pred_VP2 has a 0 or negative value.");
  if(MRGSOLVE_GET_PRED_Q   <  0) Rcpp::stop("pred_Q has a negative value.");
  if(MRGSOLVE_GET_PRED_Q2  <  0) Rcpp::stop("pred_Q2 has a negative value.");

  double ka  = MRGSOLVE_GET_PRED_KA;
  double k10 = MRGSOLVE_GET_PRED_K10;
  double k12 = MRGSOLVE_GET_PRED_K12;
  double k21 = MRGSOLVE_GET_PRED_K21;
  double k13 = MRGSOLVE_GET_PRED_K13;
  double k31 = MRGSOLVE_GET_PRED_K31;

  if(k10 <= 0) Rcpp::stop("k10 has a 0 or negative value");

  // Eigenvalues of the 3-compartment system via trigonometric cubic solution
  // Characteristic polynomial: x^3 - sigma1*x^2 + sigma2*x - sigma3 = 0
  double sigma1 = k10 + k12 + k21 + k13 + k31;
  double sigma2 = k10*k21 + k10*k31 + k12*k31 + k13*k21 + k21*k31;
  double sigma3 = k10*k21*k31;

  // Depressed cubic via substitution x = t + sigma1/3
  double p3 = sigma1 / 3.0;
  double aa = sigma2 - sigma1*sigma1 / 3.0;
  double bb = 2.0*sigma1*sigma1*sigma1 / 27.0 - sigma1*sigma2 / 3.0 + sigma3;

  // Trigonometric solution (all three roots are real for PK systems)
  // Depressed cubic: t^3 + aa*t + q = 0 where q = -bb
  // arccos argument: 3q/(2*aa) * sqrt(-3/aa) = bb/(2*sq^3) where sq = sqrt(-aa/3)
  double sq = sqrt(-aa / 3.0);
  double theta = acos(bb / (2.0 * sq * sq * sq)) / 3.0;
  double m = 2.0 * sq;

  alpha[0] = p3 + m * cos(theta);
  alpha[1] = p3 + m * cos(theta - 2.0*M_PI/3.0);
  alpha[2] = p3 + m * cos(theta - 4.0*M_PI/3.0);
  alpha[3] = ka;

  // Denominators for partial fraction decomposition
  double d0 = (alpha[1]-alpha[0])*(alpha[2]-alpha[0]);
  double d1 = (alpha[0]-alpha[1])*(alpha[2]-alpha[1]);
  double d2 = (alpha[0]-alpha[2])*(alpha[1]-alpha[2]);

  double init0=0, init1=0, init2=0, init3=0;
  double pred0=0, pred1=0, pred2=0, pred3=0;
  int eqoffset = 0;

  if(Neq == 3) {
    init0 = 0;
    init1 = this->y(0); init2 = this->y(1); init3 = this->y(2);
    eqoffset = 1;
  }
  if(Neq == 4) {
    init0 = this->y(0);
    init1 = this->y(1); init2 = this->y(2); init3 = this->y(3);
  }

  // Absorption compartment contribution
  if(Neq == 4) {
    if((init0 != 0) || (R0[0] != 0)) {

      pred0 = init0 * exp(-ka * dt);

      // Central compartment coefficients for dose absorbed from depot
      a[0] = ka*(k21-alpha[0])*(k31-alpha[0]) / ((ka-alpha[0])*d0);
      a[1] = ka*(k21-alpha[1])*(k31-alpha[1]) / ((ka-alpha[1])*d1);
      a[2] = ka*(k21-alpha[2])*(k31-alpha[2]) / ((ka-alpha[2])*d2);
      a[3] = -(a[0]+a[1]+a[2]);

      if(ka > 0) {
        pred0 += R0[0]*(1.0-exp(-ka*dt))/ka;
        pred1 +=
          PolyExp(dt,init0,0,0,0,false,a,alpha,4) +
          PolyExp(dt,0,R0[0],dt,0,false,a,alpha,4);

        // Peripheral-1 coefficients for dose from depot
        a[0] = ka*k12*(k31-alpha[0]) / ((ka-alpha[0])*d0);
        a[1] = ka*k12*(k31-alpha[1]) / ((ka-alpha[1])*d1);
        a[2] = ka*k12*(k31-alpha[2]) / ((ka-alpha[2])*d2);
        a[3] = -(a[0]+a[1]+a[2]);

        pred2 +=
          PolyExp(dt,init0,0,0,0,false,a,alpha,4) +
          PolyExp(dt,0,R0[0],dt,0,false,a,alpha,4);

        // Peripheral-2 coefficients for dose from depot
        a[0] = ka*k13*(k21-alpha[0]) / ((ka-alpha[0])*d0);
        a[1] = ka*k13*(k21-alpha[1]) / ((ka-alpha[1])*d1);
        a[2] = ka*k13*(k21-alpha[2]) / ((ka-alpha[2])*d2);
        a[3] = -(a[0]+a[1]+a[2]);

        pred3 +=
          PolyExp(dt,init0,0,0,0,false,a,alpha,4) +
          PolyExp(dt,0,R0[0],dt,0,false,a,alpha,4);
      } else {
        pred0 += R0[0]*dt;
      }
    }
  }

  // Central compartment contribution 
  if((init1 != 0) || (R0[1-eqoffset] != 0)) {

    a[0] = (k21-alpha[0])*(k31-alpha[0]) / d0;
    a[1] = (k21-alpha[1])*(k31-alpha[1]) / d1;
    a[2] = (k21-alpha[2])*(k31-alpha[2]) / d2;

    pred1 +=
      PolyExp(dt,init1,0,0,0,false,a,alpha,3) +
      PolyExp(dt,0,R0[1-eqoffset],dt,0,false,a,alpha,3);

    a[0] = k12*(k31-alpha[0]) / d0;
    a[1] = k12*(k31-alpha[1]) / d1;
    a[2] = k12*(k31-alpha[2]) / d2;

    pred2 +=
      PolyExp(dt,init1,0,0,0,false,a,alpha,3) +
      PolyExp(dt,0,R0[1-eqoffset],dt,0,false,a,alpha,3);

    a[0] = k13*(k21-alpha[0]) / d0;
    a[1] = k13*(k21-alpha[1]) / d1;
    a[2] = k13*(k21-alpha[2]) / d2;

    pred3 +=
      PolyExp(dt,init1,0,0,0,false,a,alpha,3) +
      PolyExp(dt,0,R0[1-eqoffset],dt,0,false,a,alpha,3);
  }

  // Peripheral-1 compartment contribution 
  if((init2 != 0) || (R0[2-eqoffset] != 0)) {

    // periph1 -> central: cofactor is k21*(k31-alpha)
    a[0] = k21*(k31-alpha[0]) / d0;
    a[1] = k21*(k31-alpha[1]) / d1;
    a[2] = k21*(k31-alpha[2]) / d2;

    pred1 +=
      PolyExp(dt,init2,0,0,0,false,a,alpha,3) +
      PolyExp(dt,0,R0[2-eqoffset],dt,0,false,a,alpha,3);

    // periph1 -> periph1: cofactor is (k10+k12+k13-alpha)*(k31-alpha) - k13*k31
    a[0] = ((k10+k12+k13-alpha[0])*(k31-alpha[0]) - k13*k31) / d0;
    a[1] = ((k10+k12+k13-alpha[1])*(k31-alpha[1]) - k13*k31) / d1;
    a[2] = ((k10+k12+k13-alpha[2])*(k31-alpha[2]) - k13*k31) / d2;

    pred2 +=
      PolyExp(dt,init2,0,0,0,false,a,alpha,3) +
      PolyExp(dt,0,R0[2-eqoffset],dt,0,false,a,alpha,3);

    // periph1 -> periph2: cofactor is k13*k21
    a[0] = k13*k21 / d0;
    a[1] = k13*k21 / d1;
    a[2] = k13*k21 / d2;

    pred3 +=
      PolyExp(dt,init2,0,0,0,false,a,alpha,3) +
      PolyExp(dt,0,R0[2-eqoffset],dt,0,false,a,alpha,3);
  }

  // Peripheral-2 compartment
  if((init3 != 0) || (R0[3-eqoffset] != 0)) {

    // periph2 -> central: cofactor is k31*(k21-alpha)
    a[0] = k31*(k21-alpha[0]) / d0;
    a[1] = k31*(k21-alpha[1]) / d1;
    a[2] = k31*(k21-alpha[2]) / d2;

    pred1 +=
      PolyExp(dt,init3,0,0,0,false,a,alpha,3) +
      PolyExp(dt,0,R0[3-eqoffset],dt,0,false,a,alpha,3);

    // periph2 -> periph1: cofactor is k12*k31
    a[0] = k12*k31 / d0;
    a[1] = k12*k31 / d1;
    a[2] = k12*k31 / d2;

    pred2 +=
      PolyExp(dt,init3,0,0,0,false,a,alpha,3) +
      PolyExp(dt,0,R0[3-eqoffset],dt,0,false,a,alpha,3);

    // periph2 -> periph2: cofactor is (k10+k12+k13-alpha)*(k21-alpha) - k12*k21
    a[0] = ((k10+k12+k13-alpha[0])*(k21-alpha[0]) - k12*k21) / d0;
    a[1] = ((k10+k12+k13-alpha[1])*(k21-alpha[1]) - k12*k21) / d1;
    a[2] = ((k10+k12+k13-alpha[2])*(k21-alpha[2]) - k12*k21) / d2;

    pred3 +=
      PolyExp(dt,init3,0,0,0,false,a,alpha,3) +
      PolyExp(dt,0,R0[3-eqoffset],dt,0,false,a,alpha,3);
  }

  if(Neq == 3) {
    this->y(0,pred1);
    this->y(1,pred2);
    this->y(2,pred3);
  }
  if(Neq == 4) {
    this->y(0,pred0);
    this->y(1,pred1);
    this->y(2,pred2);
    this->y(3,pred3);
  }
}


/**
 * Calculate PK model polyexponentials.
 * 
 * 
 * 
 */
double PolyExp(const double& x,
               const double& dose,
               const double& rate,
               const double& xinf,
               const double& tau,
               const bool ss,
               const dvec& a,
               const dvec& alpha,
               const int n) {
  
  double result=0, bolusResult, dx, nlntv ;
  double inf=1E9;
  //maximum value for a double in C++
  int i;
  
  //UPDATE DOSE
  if (dose>0) {
    if((tau<=0)&&(x>=0)) {
      for(i=0;i<n; ++i){result += a[i]*exp(-alpha[i]*x);}
    }
    else if(!ss)  {
      nlntv=x/tau+1;
      dx=x-trunc(x/tau)*tau; // RISKY, but preliminary results suggest that trunc
      // works on Stan variables.
      for(i=0;i<n;++i) {
        result += a[i]*exp(-alpha[i]*x)
        *(1-exp(-nlntv*alpha[i]*tau))/(1-exp(-alpha[i]*tau));
      }
    }
    
    else {
      dx = x-trunc(x/tau)*tau;
      for(i=0;i<n;++i) result += a[i]*exp(-alpha[i]*x)/(1-exp(-alpha[i]*tau));
    }
  }
  bolusResult = dose*result;
  
  //UPDATE RATE
  result=0;
  if((rate>0)&&(xinf<inf)) {
    if(tau<=0) {
      if(x>=0) {
        if(x<=xinf) {
          for(i=0;i<n;++i) result += a[i]*(1-exp(-alpha[i]*x))/alpha[i];
        }
        else {
          for(i=0;i<n;++i) {
            result += a[i]*(1-exp(-alpha[i]*xinf))*exp(-alpha[i]*(x-xinf))/alpha[i];
          }
        }
      }
    }
    
    else if(!ss) {
      if(xinf <= tau) Rcpp::stop("xinf <= tau in PolyExp");
      //assert(xinf <= tau); //and other case later, says Bill
      dx=x-trunc(x/tau)*tau;
      nlntv=trunc(x/tau)+1;
      if(dx<=xinf) {
        for(i=0;i<n;++i) {
          if(n>1) {
            result += a[i]*(1-exp(-alpha[i]*xinf))*exp(-alpha[i]*(dx-xinf+tau))
            * (1-exp(-(nlntv-1)*alpha[i]*tau))/(1-exp(-alpha[i]*tau))/alpha[i];
          }
          result += a[i]*(1-exp(-alpha[i]*dx))/alpha[i];
        }
      }
      else  {
        for(i=0;i<n;++i) {
          result += a[i] * (1 - exp(-alpha[i]*xinf))*exp(-alpha[i]*(dx-xinf)) *
            (1-exp(-nlntv*alpha[i]*tau))/(1-exp(-alpha[i]*tau)) / alpha[i];
        }
      }
    }
    
    else {
      if(xinf <= tau) Rcpp::stop("xinf <= tau in PolyExp");
      dx = x - trunc(x/tau)*tau;
      nlntv = trunc(x/tau)+1;
      if (dx <= xinf) {
        for(i=0;i<n;++i) {
          result += a[i] * (1 - exp(-alpha[i]*xinf))*exp(-alpha[i]*(dx-xinf+tau)) /
            (1-exp(-alpha[i]*tau)) / alpha[i] + a[i] * (1 - exp(-alpha[i]*dx)) / alpha[i];
        }
      }
      else {
        for(i=0;i<n;++i) {
          result += a[i] * (1 - exp(-alpha[i]*xinf))*exp(-alpha[i]*(dx-xinf)) / (1-exp(-alpha[i]*tau)) / alpha[i];
        }
      }
    }
  }
  
  else  {
    if(!ss) {
      if(x>=0) {
        for(i=0;i<n;++i) result +=a[i]*(1-exp(-alpha[i]*x))/alpha[i];
      }
    }
    else {
      for(i=0;i<n;++i) result += a[i]/alpha[i];
    }
  }
  return bolusResult + rate*result;
}

void odeproblem::copy_parin(const Rcpp::List& parin, const Rcpp::S4& mod) {
  advan(Rcpp::as<int>(mod.slot("advan")));
  ss_n = Rcpp::as<int>(parin["ss_n"]);
  ss_fixed = Rcpp::as<bool>(parin["ss_fixed"]);
  Rtol = Rcpp::as<double>(mod.slot("rtol"));
  Atol = Rcpp::as<double>(mod.slot("atol"));
  ssRtol = Rcpp::as<double>(mod.slot("ss_rtol"));
  ssAtol = Rcpp::as<double>(mod.slot("ss_atol"));
  if(is_ode()) {
    ssRtol = std::max(ssRtol,Rtol);
    ssAtol = std::max(ssAtol,Atol);
  }
  Do_Init_Calc = Rcpp::as<bool>(parin["do_init_calc"]);
  Ss_cmt = Rcpp::as<std::vector<int>>(mod.slot("ss_cmt"));
  interrupt = Rcpp::as<int>(parin["interrupt"]);
}

void odeproblem::copy_funs(const Rcpp::List& funs) {
  *reinterpret_cast<void**>(&Inits)  = R_ExternalPtrAddr(funs["main"]);
  *reinterpret_cast<void**>(&Table)  = R_ExternalPtrAddr(funs["table"]);
  *reinterpret_cast<void**>(&Event)  = R_ExternalPtrAddr(funs["event"]);
  *reinterpret_cast<void**>(&Derivs) = R_ExternalPtrAddr(funs["ode"]);
  *reinterpret_cast<void**>(&Config) = R_ExternalPtrAddr(funs["config"]);
}

void odeproblem::advan(int x) {
  Advan = x;
  if(is_ode()) return;
  
  if((x==1) || (x ==2)) {
    a.assign(2,0.0);
    alpha.assign(2,0.0);
  }
  
  if((x==3) || (x==4)) {
    a.assign(3,0.0);
    alpha.assign(3,0.0);
  }

  if((x==11) || (x==12)) {
    a.assign(4,0.0);
    alpha.assign(4,0.0);
  }
}

/**
 * Call the <code>$MAIN</code> function from a model object.
 * 
 * @param lparam model parameter value
 * @param linit model initial contition values
 * @param Neta number of rows in <code>OMEGA</code>
 * @param Neps number of rows in <code>SIGMA</code>
 * @param capture vector of capture names
 * @param funs a list of model function pointers
 * @return list with updated initial conditions, number of paramerters,
 * and number of equations
 * 
 */
// [[Rcpp::export]]
Rcpp::List TOUCH_FUNS(const Rcpp::List& funs,
                      const Rcpp::S4 mod) {
  
  Rcpp::List ans;
  
  Rcpp::Environment envir = mod.slot("envir");
  Rcpp::S4 paramS4 = mod.slot("param");
  Rcpp::List lparam = paramS4.slot("data");
  Rcpp::S4 initS4 = mod.slot("init");
  Rcpp::List linit = initS4.slot("data");
  Rcpp::CharacterVector capture = mod.slot("capture");
  
  lparam = Rcpp::clone(lparam);
  linit = Rcpp::clone(linit);
  capture = Rcpp::clone(capture);
  
  Rcpp::NumericVector init(linit.size());
  for(int i = 0; i < linit.size(); ++i) { 
    init[i] = linit[i];
  }
  
  odeproblem prob(lparam, init, funs, capture.size());
  prob.omega(mod);
  prob.sigma(mod);
  prob.set_eta();
  prob.set_eps();
  prob.copy_sigma_diagonals();
  prob.pass_envir(&envir);
  prob.newind(0);

  // Look like a single subject with a single output row
  prob.nid(1);
  prob.idn(0);
  prob.nrow(1);
  prob.rown(0);
  prob.irown(0);
  prob.inrow(1);

  prob.config_call();
  prob.init_call(0.0);
  
  Rcpp::NumericVector init_val(linit.size());
  
  for(int i=0; i < (prob.neq()); ++i) {
    init_val[i] = prob.init(i);
  }
  
  ans["init"] = init_val;
  ans["npar"] = prob.npar();
  ans["neq"] = prob.neq();
  
  return(ans);
}

void odeproblem::omega(const Rcpp::S4& mod) {
  const Rcpp::S4 omega = mod.slot("omega");
  Omega = MAKEMATRIX(omega);
}

void odeproblem::sigma(const Rcpp::S4& mod) {
  const Rcpp::S4 sigma = mod.slot("sigma");
  Sigma = MAKEMATRIX(sigma);
}

void odeproblem::copy_sigma_diagonals() {
  if(d.SIGMA.size() < Sigma.n_cols) {
    d.SIGMA.assign(Sigma.n_cols, 0.0);  
  }
  for(size_t i = 0; i < Sigma.n_cols; ++i) {
    d.SIGMA[i] = Sigma(i,i);  
  }
}

arma::mat odeproblem::mv_omega(int n) {
  return MVGAUSS(Omega, n);
}

arma::mat odeproblem::mv_sigma(int n) {
  return MVGAUSS(Sigma, n);
}
