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
 * @file TSIT54.cpp
 *
 * Tsitouras, Ch. (2011). Runge-Kutta pairs of order 5(4) satisfying only the
 * first column simplifying assumption. Computers & Mathematics with
 * Applications 62(2), 770-775.
 *
 * The coefficients and their sources are in coefficients/tsit54_coefs.h.
 */

#include <algorithm>
#include <cmath>
#include <cstring>
#include <limits>
#include "TSIT54.h"
#include "RKControl.h"
#include "coefficients/tsit54_coefs.h"

// h * rho at which a step is at the edge of the stability region
#define TSIT54_STIFF_BOUND 3.25

TSIT54::TSIT54(int neq, const Rcpp::S4& mod) {
  n = neq;
  ws.assign(11 * static_cast<size_t>(std::max(n, 1)), 0.0);
  double* p = ws.data();
  k1 = p; k2 = p + n; k3 = p + 2*n; k4 = p + 3*n; k5 = p + 4*n;
  k6 = p + 5*n; k7 = p + 6*n; ytmp = p + 7*n; ynew = p + 8*n;
  yc = p + 9*n; yold = p + 10*n;
  ylast.assign(n, 0.0);

  hmax = Rcpp::as<double>(mod.slot("hmax"));
  hmin = Rcpp::as<double>(mod.slot("hmin"));
  Maxsteps = Rcpp::as<int>(mod.slot("maxsteps"));
  Rtol = Rcpp::as<double>(mod.slot("rtol"));
  Atol = Rcpp::as<double>(mod.slot("atol"));
  itol = Rcpp::as<int>(mod.slot("itol"));
  if(itol > 1) {
    setup_tol_vectors(mod);
  } else {
    rtol_.assign(n, Rtol);
    atol_.assign(n, Atol);
  }

  stiff.configure(StiffDetect::read_limit(mod.slot("stiffsteps")), TSIT54_STIFF_BOUND);
  rkcontrol::check_settings("tsit", hmax, hmin, rtol_, atol_, n);

  t = 0.0; tn = 0.0; hlast = 0.0; hnext = 0.0; qold = 1e-4;
  have_step = false; fsal_pending = false; landed_ = false;
  nst = 0;
}

void TSIT54::setup_tol_vectors(const Rcpp::S4& mod) {
  Rcpp::NumericVector xatol = Rcpp::as<Rcpp::NumericVector>(mod.slot("vec_atol"));
  Rcpp::NumericVector xrtol = Rcpp::as<Rcpp::NumericVector>(mod.slot("vec_rtol"));
  if(static_cast<int>(xatol.size()) != n || static_cast<int>(xrtol.size()) != n) {
    Rcpp::stop("itol is > 1, but atol/rtol vector(s) are not the expected size.");
  }
  atol_.assign(xatol.begin(), xatol.end());
  rtol_.assign(xrtol.begin(), xrtol.end());
}

// Initial step size: Hairer, Norsett & Wanner, Solving ODEs I, II.4
double TSIT54::init_h(LSODA_ODE_SYSTEM_TYPE f, double tend, dtype data) {
  double d0 = 0, d1 = 0;
  for(int j = 0; j < n; ++j) {
    const double s = wt(j, yc[j], yc[j]);
    d0 += (yc[j] / s) * (yc[j] / s);
    d1 += (k1[j] / s) * (k1[j] / s);
  }
  d0 = std::sqrt(d0 / n);
  d1 = std::sqrt(d1 / n);
  double h0 = (d0 < 1e-5 || d1 < 1e-5) ? 1e-6 : 0.01 * d0 / d1;
  h0 = std::min(h0, tend - t);
  for(int j = 0; j < n; ++j) ytmp[j] = yc[j] + h0 * k1[j];
  f(t + h0, ytmp, k2, data);
  double d2 = 0;
  for(int j = 0; j < n; ++j) {
    const double e = (k2[j] - k1[j]) / wt(j, yc[j], yc[j]);
    d2 += e * e;
  }
  d2 = std::sqrt(d2 / n) / h0;
  const double m = std::max(d1, d2);
  const double h1 = (m <= 1e-15) ? std::max(1e-6, h0 * 1e-3)
    : std::pow(0.01 / m, 1.0 / 5.0);
  return std::min(100 * h0, h1);
}

// 4th order continuous extension on the last accepted step; uses the
// stages that are already in the workspace
bool TSIT54::interp(double tout, double* y) const {
  const double th = (tout - tn) / hlast;
  const double th2 = th * th;
  double bw[7];
  bw[0] = th * (tsit54::R[0][0] + th * (tsit54::R[0][1] +
    th * (tsit54::R[0][2] + th * tsit54::R[0][3])));
  for(int i = 1; i < 7; ++i) {
    bw[i] = th2 * (tsit54::R[i][0] + th * (tsit54::R[i][1] + th * tsit54::R[i][2]));
  }
  const double* const kk[7] = {k1, k2, k3, k4, k5, k6, k7};
  for(int j = 0; j < n; ++j) {
    double s = 0.0;
    for(int i = 0; i < 7; ++i) s += bw[i] * kk[i][j];
    y[j] = yold[j] + hlast * s;
    if(!std::isfinite(y[j])) return false;
  }
  return true;
}

void TSIT54::update(LSODA_ODE_SYSTEM_TYPE f, std::vector<double>& y,
                   double tfrom, double tout, int* istate, bool land,
                   dtype data) {

  if(n < 1 || tfrom == tout) return;
  landed_ = false;
  double* const kk[7] = {k1, k2, k3, k4, k5, k6, k7};

  // Restart if told to or if the state was changed behind our back
  if(*istate == 1 || !have_step ||
     std::memcmp(y.data(), ylast.data(), n * sizeof(double)) != 0) {
    std::copy(y.begin(), y.end(), yc);
    t = tfrom;
    f(t, yc, k1, data);
    have_step = false;
    fsal_pending = false;
    for(int j = 0; j < n; ++j) {
      if(!std::isfinite(k1[j]) || !std::isfinite(yc[j])) {
        *istate = -10;
        return;
      }
    }
    if(hnext <= 0) hnext = init_h(f, tout, data);
    qold = 1e-4;
  }
  *istate = 2;

  const bool trunc = land;
  int steps = 0;

  for(;;) {

    // An earlier step may already cover tout
    if(tout <= t) {
      if(have_step && tout < t) {
        if(!interp(tout, y.data())) {
          *istate = -10;
          return;
        }
      } else {
        std::copy(yc, yc + n, y.begin());
        // k7 is f(t, yc) only if this call took the step
        landed_ = steps > 0;
      }
      std::copy(y.begin(), y.end(), ylast.begin());
      return;
    }

    if(++steps > Maxsteps) {
      *istate = -1;
      return;
    }

    // First stage of this step is the last stage of the previous step
    if(fsal_pending) {
      std::copy(k7, k7 + n, k1);
      fsal_pending = false;
    }

    double h = hnext;
    bool truncated, landing;
    h = rkcontrol::clip_step(h, hmax, hmin, trunc, tout - t, truncated, landing);
    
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

      for(int i = 1; i < 7; ++i) {
        double* const out = (i == 6) ? ynew : ytmp;
        for(int j = 0; j < n; ++j) {
          double s = 0.0;
          for(int m = 0; m < i; ++m) s += tsit54::A[i][m] * kk[m][j];
          out[j] = yc[j] + h * s;
        }
        f(t + tsit54::C[i] * h, out, kk[i], data);
      }

      double err2 = 0;
      for(int j = 0; j < n; ++j) {
        double e = 0.0;
        for(int m = 0; m < 7; ++m) e += tsit54::BT[m] * kk[m][j];
        e *= h;
        const double s = wt(j, yc[j], ynew[j]);
        err2 += (e / s) * (e / s);
      }
      const double err = std::sqrt(err2 / n);

      if(std::isfinite(err) && err <= 1.0) { // accept
        ++nst;
        // Stages 6 and 7 are both at the end of the step; steps cut short by 
        // tout or capped by hmax say little about stability
        if(stiff.on() && !truncated && !capped) {
          stiff.measure(n, h, k6, k7, ytmp, ynew, 
                        [&](int j) {return wt(j, yc[j], ynew[j]);});
          if(stiff.accept()) {
            *istate = -11;
            return;
          }
        }
        // PI controller (Soderlind 2002; Hairer), safety 0.9, growth limited 
        // to [0.2, 10]
        const double q = rkcontrol::pi_factor(err, qold, 0.14, 0.08);
        qold = std::max(err, 1e-4);
        const double hnew = h / q;
        // A step cut short to hit tout says little about the step size
        hnext = truncated ? std::max(hnext, hnew) : hnew;
        tn = t;
        hlast = h;
        t = tnew;
        double* tmp = yold;
        yold = yc;
        yc = ynew;
        ynew = tmp;
        have_step = true;
        fsal_pending = true;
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
        h *= std::max(0.2, 0.9 * std::pow(err, -0.2));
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
