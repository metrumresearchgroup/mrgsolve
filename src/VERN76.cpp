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
 * @file VERN76.cpp
 *
 * Verner, J. H. (2010). Numerically optimal Runge-Kutta pairs with 
 * interpolants. Numerical Algorithms 53, 383-396. Coefficients (the
 * RKV76.IIa.Efficient pair) and their sources: see
 * coefficients/vern76_coefs.h.
 */

#include <algorithm>
#include <cmath>
#include <cstring>
#include <limits>
#include "VERN76.h"
#include "RKControl.h"
#include "coefficients/vern76_coefs.h"

// h * rho at which a step is at the edge of the stability region
#define VERN76_STIFF_BOUND 4.3

VERN76::VERN76(int neq, const Rcpp::S4& mod) {
  n = neq;
  const size_t nn = static_cast<size_t>(std::max(n, 1));
  K.assign(16 * nn, 0.0);
  ytmp.assign(nn, 0.0); ynew.assign(nn, 0.0); yc.assign(nn, 0.0);
  yold.assign(nn, 0.0); ylast.assign(nn, 0.0);
  
  hmax = Rcpp::as<double>(mod.slot("hmax"));
  hmin = Rcpp::as<double>(mod.slot("hmin"));
  Maxsteps = Rcpp::as<int>(mod.slot("maxsteps"));
  Rtol = Rcpp::as<double>(mod.slot("rtol"));
  Atol = Rcpp::as<double>(mod.slot("atol"));
  itol = Rcpp::as<int>(mod.slot("itol"));
  if(itol > 1) {
    setup_tol_vectors(mod);
  } else {
    rtol_.assign(nn, Rtol);
    atol_.assign(nn, Atol);
  }

  stiff.configure(StiffDetect::read_limit(mod.slot("stiffsteps")), VERN76_STIFF_BOUND);
  rkcontrol::check_settings("vern", hmax, hmin, rtol_, atol_, n);
  
  t = 0.0; tn = 0.0; hlast = 0.0; hnext = 0.0; qold = 1e-4;
  have_step = false; extras_ready = false;
  nst = 0;
}

void VERN76::setup_tol_vectors(const Rcpp::S4& mod) {
  Rcpp::NumericVector xatol = Rcpp::as<Rcpp::NumericVector>(mod.slot("vec_atol"));
  Rcpp::NumericVector xrtol = Rcpp::as<Rcpp::NumericVector>(mod.slot("vec_rtol"));
  if(static_cast<int>(xatol.size()) != n || static_cast<int>(xrtol.size()) != n) {
    Rcpp::stop("itol is > 1, but atol/rtol vector(s) are not the expected size.");
  }
  atol_.assign(xatol.begin(), xatol.end());
  rtol_.assign(xrtol.begin(), xrtol.end());
}

// Initial step size: Hairer, Norsett & Wanner, Solving ODEs I, II.4; k1 must 
// hold f(t, yc)
double VERN76::init_h(LSODA_ODE_SYSTEM_TYPE f, double tend, dtype data) {
  const double* f0 = k(1);
  double d0 = 0, d1 = 0;
  for(int j = 0; j < n; ++j) {
    const double s = wt(j, yc[j], yc[j]);
    d0 += (yc[j] / s) * (yc[j] / s);
    d1 += (f0[j] / s) * (f0[j] / s);
  }
  d0 = std::sqrt(d0 / n);
  d1 = std::sqrt(d1 / n);
  double h0 = (d0 < 1e-5 || d1 < 1e-5) ? 1e-6 : 0.01 * d0 / d1;
  h0 = std::min(h0, tend - t);
  for(int j = 0; j < n; ++j) ytmp[j] = yc[j] + h0 * f0[j];
  f(t + h0, ytmp.data(), k(2), data);
  double d2 = 0;
  for(int j = 0; j < n; ++j) {
    const double e = (k(2)[j] - f0[j]) / wt(j, yc[j], yc[j]);
    d2 += e * e;
  }
  d2 = std::sqrt(d2 / n) / h0;
  const double m = std::max(d1, d2);
  const double h1 = (m <= 1e-15) ? std::max(1e-6, h0 * 1e-3) 
    : std::pow(0.01 / m, 1.0 / 8.0);
  return std::min(100 * h0, h1);
}

// argument of stage i: yc + h * sum(a_ij k_j)
void VERN76::stage_arg(int i, double h, double* out) {
  for(int j = 0; j < n; ++j) {
    double s = 0;
    for(int m = 1; m < i; ++m) {
      const double a = vern76::A[i][m];
      if(a != 0.0) s += a * k(m)[j];
    }
    out[j] = yc[j] + h * s;
  }
}

// One step of size h from (t, yc); k1 holds f(t, yc). Returns the scaled 
// error norm.
double VERN76::attempt(LSODA_ODE_SYSTEM_TYPE f, double h, bool measure, 
                       dtype data) {
  for(int i = 2; i <= 8; ++i) {
    stage_arg(i, h, ytmp.data());
    f(t + vern76::C[i] * h, ytmp.data(), k(i), data);
  }
  stage_arg(9, h, ytmp.data());
  f(t + h, ytmp.data(), k(9), data);
  stage_arg(10, h, ynew.data()); // ynew is scratch here
  f(t + h, ynew.data(), k(10), data);
  
  // Stages 9 and 10 are both at the end of the step; ytmp and ynew still hold 
  // their arguments
  if(measure) {
    stiff.measure(n, h, k(9), k(10), ytmp.data(), ynew.data(), 
                  [&](int j) {return wt(j, yc[j], ynew[j]);});
  }
  
  double err2 = 0;
  for(int j = 0; j < n; ++j) {
    double sol = 0, er = 0;
    for(int i = 1; i <= 9; ++i) sol += vern76::B[i] * k(i)[j];
    for(int i = 1; i <= 10; ++i) er += vern76::BT[i] * k(i)[j];
    ynew[j] = yc[j] + h * sol;
    const double e = h * er;
    const double s = wt(j, yc[j], ynew[j]);
    err2 += (e / s) * (e / s);
  }
  return std::sqrt(err2 / n);
}

// The six extra stages for the dense output of the last accepted step; they 
// are built on the stages of that step, which are still in place
bool VERN76::extras(LSODA_ODE_SYSTEM_TYPE f, dtype data) {
  for(int i = 11; i <= 16; ++i) {
    for(int j = 0; j < n; ++j) {
      double s = 0;
      for(int m = 1; m < i; ++m) {
        const double a = vern76::AX[i][m];
        if(a != 0.0) s += a * k(m)[j];
      }
      ytmp[j] = yold[j] + hlast * s;
    }
    f(tn + vern76::CX[i] * hlast, ytmp.data(), k(i), data);
    for(int j = 0; j < n; ++j) {
      if(!std::isfinite(k(i)[j])) return false;
    }
  }
  extras_ready = true;
  return true;
}

bool VERN76::interp(LSODA_ODE_SYSTEM_TYPE f, double tout, double* y, dtype data) {
  if(!extras_ready && !extras(f, data)) return false;
  const double th = (tout - tn) / hlast;
  static const int idx[13] = {1, 4, 5, 6, 7, 8, 9, 11, 12, 13, 14, 15, 16};
  double bw[17];
  for(int q = 1; q < 13; ++q) {
    const int i = idx[q];
    double poly = 0;
    for(int m = 5; m >= 0; --m) poly = poly * th + vern76::R[i][m]; // r_i2..r_i7
    bw[i] = th * th * poly;
  }
  double poly = 0;
  for(int m = 6; m >= 0; --m) poly = poly * th + vern76::R[1][m]; // r011..r017
  bw[1] = th * poly;
  for(int j = 0; j < n; ++j) {
    double s = 0;
    for(int q = 0; q < 13; ++q) s += bw[idx[q]] * k(idx[q])[j];
    y[j] = yold[j] + hlast * s;
    if(!std::isfinite(y[j])) return false;
  }
  return true;
}

void VERN76::update(LSODA_ODE_SYSTEM_TYPE f, std::vector<double>& y, 
                   double tfrom, double tout, int* istate, bool land, 
                   dtype data) {
  
  if(n < 1 || tfrom == tout) return;
  
  // Restart if told to or if the state was changed behind our back
  if(*istate == 1 || !have_step || 
     std::memcmp(y.data(), ylast.data(), n * sizeof(double)) != 0) {
    std::copy(y.begin(), y.end(), yc.begin());
    t = tfrom;
    f(t, yc.data(), k(1), data);
    have_step = false;
    extras_ready = false;
    for(int j = 0; j < n; ++j) {
      if(!std::isfinite(k(1)[j]) || !std::isfinite(yc[j])) {
        *istate = -10;
        return;
      }
    }
    if(hnext <= 0) hnext = init_h(f, tout, data);
    qold = 1e-4;
  }
  *istate = 2;
  
  int steps = 0;
  
  for(;;) {
    
    // An earlier step may already cover tout
    if(tout <= t) {
      if(have_step && tout < t) {
        if(!interp(f, tout, y.data(), data)) {
          *istate = -10;
          return;
        }
      } else {
        std::copy(yc.begin(), yc.begin() + n, y.begin());
      }
      std::copy(y.begin(), y.end(), ylast.begin());
      return;
    }
    
    if(++steps > Maxsteps) {
      *istate = -1;
      return;
    }
    
    // Not first-same-as-last: the first stage is a fresh evaluation
    if(have_step) {
      f(t, yc.data(), k(1), data);
    }
    
    double h = hnext;
    bool truncated, landing;
    h = rkcontrol::clip_step(h, hmax, hmin, land, tout - t, truncated, landing);
    
    bool nonfinite = false;
    bool tried_min = false;
    double tfail = std::numeric_limits<double>::infinity(); // end of a rejected step
    for(;;) { // step attempts
      
      if(!rkcontrol::min_step(h, t, hmin, landing, nonfinite, tried_min)) {
        *istate = nonfinite ? -10 : -2;
        return;
      }
      
      // Eligibility for stiffness detection is about the step asked for, not 
      // its rounded duration
      const bool capped = hmax > 0 && h >= hmax;
      
      // Use the step the clock can actually represent
      const double tnew = rkcontrol::step_end(t, h, landing, tout, tfail);
      if(!(tnew > t)) {
        *istate = -2;
        return;
      }
      h = tnew - t;
      
      // Steps cut short to hit tout or capped by hmax say little about 
      // stiffness
      const bool measure = stiff.on() && !truncated && !capped;
      const double err = attempt(f, h, measure, data);
      
      if(std::isfinite(err) && err <= 1.0) { // accept
        ++nst;
        if(measure && stiff.accept()) {
          *istate = -11;
          return;
        }
        // PI controller (Soderlind 2002; Hairer), safety 0.9, growth limited 
        // to [0.2, 10]
        const double q = rkcontrol::pi_factor(err, qold, 0.7 / 7.0, 0.4 / 7.0);
        qold = std::max(err, 1e-4);
        const double hnew = h / q;
        // A step cut short to hit tout says little about the step size 
        hnext = truncated ? std::max(hnext, hnew) : hnew;
        tn = t;
        hlast = h;
        t = tnew;
        std::swap(yold, yc);
        std::swap(yc, ynew);
        have_step = true;
        extras_ready = false;
        break;
      }
      
      // A landing step shorter than hmin cannot be retried smaller, and a retry
      // raised to hmin would pass tout
      const bool sub_min = landing && h < hmin;
      tfail = tnew;
      if(!std::isfinite(err)) {
        nonfinite = true;
        h *= 0.2;
      } else {
        h *= std::max(0.2, 0.9 * std::pow(err, -1.0 / 7.0));
      }
      if(sub_min) {
        *istate = nonfinite ? -10 : -2;
        return;
      }
      truncated = false;
      landing = false;
      hnext = h;
    }
  }
}
