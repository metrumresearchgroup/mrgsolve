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
 * @file TSIT5.cpp
 *
 * Tsitouras, Ch. (2011). Runge-Kutta pairs of order 5(4) satisfying only the
 * first column simplifying assumption. Computers & Mathematics with
 * Applications 62(2), 770-775.
 */

#include <algorithm>
#include <cmath>
#include <cstring>
#include "TSIT5.h"

TSIT5::TSIT5(int neq, const Rcpp::S4& mod) {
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

  t = 0.0; tn = 0.0; hlast = 0.0; hnext = 0.0; qold = 1e-4;
  have_step = false; fsal_pending = false; landed_ = false;
  rho_ = 0.0; hacc_ = 0.0; hr_ = 0.0; nstats = 0;
  nst = 0; nrej = 0; nfe = 0;
}

void TSIT5::setup_tol_vectors(const Rcpp::S4& mod) {
  Rcpp::NumericVector xatol = Rcpp::as<Rcpp::NumericVector>(mod.slot("vec_atol"));
  Rcpp::NumericVector xrtol = Rcpp::as<Rcpp::NumericVector>(mod.slot("vec_rtol"));
  if(static_cast<int>(xatol.size()) != n || static_cast<int>(xrtol.size()) != n) {
    Rcpp::stop("itol is > 1, but atol/rtol vector(s) are not the expected size.");
  }
  atol_.assign(xatol.begin(), xatol.end());
  rtol_.assign(xrtol.begin(), xrtol.end());
}

// Initial step size: Hairer, Norsett & Wanner, Solving ODEs I, II.4
double TSIT5::init_h(LSODA_ODE_SYSTEM_TYPE f, double tend, dtype data) {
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
  ++nfe;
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
void TSIT5::interp(double tout, double* y) const {
  const double th = (tout - tn) / hlast;
  const double th2 = th * th;
  const double b1 = th * (1.0 + th * (-2.763706197274826 +
    th * (2.9132554618219126 + th * -1.0530884977290216)));
  const double b2 = th2 * (0.13169999999999998 +
    th * (-0.22339999999999999 + th * 0.1017));
  const double b3 = th2 * (3.9302962368947516 +
    th * (-5.941033872131505 + th * 2.490627285651253));
  const double b4 = th2 * (-12.411077166933676 +
    th * (30.33818863028232 + th * -16.548102889244902));
  const double b5 = th2 * (37.50931341651104 +
    th * (-88.1789048947664 + th * 47.37952196281928));
  const double b6 = th2 * (-27.896526289197286 +
    th * (65.09189467479366 + th * -34.87065786149661));
  const double b7 = th2 * (1.5 + th * (-4.0 + th * 2.5));
  for(int j = 0; j < n; ++j) {
    y[j] = yold[j] + hlast * (b1 * k1[j] + b2 * k2[j] + b3 * k3[j] +
      b4 * k4[j] + b5 * k5[j] + b6 * k6[j] + b7 * k7[j]);
  }
}

void TSIT5::update(LSODA_ODE_SYSTEM_TYPE f, std::vector<double>& y,
                   double tfrom, double tout, int* istate, bool land,
                   dtype data) {

  if(n < 1 || tfrom == tout) return;
  landed_ = false;

  // Restart if told to or if the state was changed behind our back
  if(*istate == 1 || !have_step ||
     std::memcmp(y.data(), ylast.data(), n * sizeof(double)) != 0) {
    std::copy(y.begin(), y.end(), yc);
    t = tfrom;
    f(t, yc, k1, data);
    ++nfe;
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
      if(have_step && tout < t - 1e-12 * std::fabs(t)) {
        interp(tout, y.data());
      } else {
        std::copy(yc, yc + n, y.begin());
        landed_ = true;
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
    bool truncated = false;
    if(hmax > 0) h = std::min(h, hmax);
    if(trunc) {
      const double rem = tout - t;
      if(rem <= h) {
        h = rem;
        truncated = true;
      } else if(rem < 2 * h) {
        h = 0.5 * rem; // avoid a tiny last step
        truncated = true;
      }
    }

    bool nonfinite = false;
    for(;;) { // step attempts

      if(!std::isfinite(h) || t + h == t || h < hmin) {
        *istate = nonfinite ? -10 : -2;
        return;
      }

      for(int j = 0; j < n; ++j) {
        ytmp[j] = yc[j] + h * 0.161 * k1[j];
      }
      f(t + 0.161 * h, ytmp, k2, data);
      for(int j = 0; j < n; ++j) {
        ytmp[j] = yc[j] + h * (-0.008480655492356989 * k1[j] +
          0.335480655492357 * k2[j]);
      }
      f(t + 0.327 * h, ytmp, k3, data);
      for(int j = 0; j < n; ++j) {
        ytmp[j] = yc[j] + h * (2.8971530571054935 * k1[j] -
          6.359448489975075 * k2[j] + 4.3622954328695815 * k3[j]);
      }
      f(t + 0.9 * h, ytmp, k4, data);
      for(int j = 0; j < n; ++j) {
        ytmp[j] = yc[j] + h * (5.325864828439257 * k1[j] -
          11.748883564062828 * k2[j] + 7.4955393428898365 * k3[j] -
          0.09249506636175525 * k4[j]);
      }
      f(t + 0.9800255409045097 * h, ytmp, k5, data);
      for(int j = 0; j < n; ++j) {
        ytmp[j] = yc[j] + h * (5.86145544294642 * k1[j] -
          12.92096931784711 * k2[j] + 8.159367898576159 * k3[j] -
          0.071584973281401 * k4[j] - 0.028269050394068383 * k5[j]);
      }
      f(t + h, ytmp, k6, data);
      for(int j = 0; j < n; ++j) {
        ynew[j] = yc[j] + h * (0.09646076681806523 * k1[j] + 0.01 * k2[j] +
          0.4798896504144996 * k3[j] + 1.379008574103742 * k4[j] -
          3.290069515436081 * k5[j] + 2.324710524099774 * k6[j]);
      }
      f(t + h, ynew, k7, data);
      nfe += 6;

      double err2 = 0;
      for(int j = 0; j < n; ++j) {
        const double e = h * (-0.00178001105222577714 * k1[j] -
          0.0008164344596567469 * k2[j] + 0.007880878010261995 * k3[j] -
          0.1447110071732629 * k4[j] + 0.5823571654525552 * k5[j] -
          0.45808210592918697 * k6[j] + (1.0 / 66.0) * k7[j]);
        const double s = wt(j, yc[j], ynew[j]);
        err2 += (e / s) * (e / s);
      }
      const double err = std::sqrt(err2 / n);

      if(std::isfinite(err) && err <= 1.0) { // accept
        ++nst;
        // PI controller; Soderlind (2002) via Hairer, beta1 = 0.7/5,
        // beta2 = 0.4/5, safety 0.9, growth limited to [0.2, 10]
        const double q11 = std::pow(std::max(err, 1e-10), 0.14);
        double q = q11 / std::pow(qold, 0.08);
        q = std::min(5.0, std::max(0.1, q / 0.9));
        qold = std::max(err, 1e-4);
        if(!truncated) {
          // Stages 6 and 7 are f at the same time, at ytmp and ynew
          double num = 0, den = 0;
          for(int j = 0; j < n; ++j) {
            const double dk = k7[j] - k6[j];
            const double dy = ynew[j] - ytmp[j];
            num += dk * dk;
            den += dy * dy;
          }
          const double r = (den > 0) ? std::sqrt(num / den) : 0.0;
          const double ha = h * std::pow(std::max(err, 1e-6), -0.2);
          rho_ = (nstats == 0) ? r : 0.7 * rho_ + 0.3 * r;
          hacc_ = (nstats == 0) ? ha : 0.7 * hacc_ + 0.3 * ha;
          hr_ = (nstats == 0) ? h * r : 0.7 * hr_ + 0.3 * h * r;
          ++nstats;
        }
        const double hnew = h / q;
        // A step cut short to hit tout says little about the step size
        hnext = truncated ? std::max(hnext, hnew) : hnew;
        tn = t;
        hlast = h;
        t += h;
        double* tmp = yold;
        yold = yc;
        yc = ynew;
        ynew = tmp;
        have_step = true;
        fsal_pending = true;
        break;
      }

      ++nrej;
      if(!std::isfinite(err)) {
        nonfinite = true;
        h *= 0.2;
      } else {
        h *= std::max(0.2, 0.9 * std::pow(err, -0.2));
      }
      truncated = false;
      hnext = h;
    }
  }
}
