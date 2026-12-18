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
 * @file RODAS5P.cpp
 *
 * Steinebach, G. (2023). Construction of Rosenbrock-Wanner method Rodas5P and
 * numerical benchmarks within the Julia Differential Equations package. BIT
 * Numerical Mathematics 63, 27. Coefficients as published in 
 * SciML/OrdinaryDiffEq.jl (rosenbrock_tableaus.jl).
 */

#include <algorithm>
#include <cmath>
#include <cstring>
#include "RODAS5P.h"

namespace {

const double GAMMA = 0.21193756319429014;

const double A[8][8] = {
  {0, 0, 0, 0, 0, 0, 0, 0},
  {3.0, 0, 0, 0, 0, 0, 0, 0},
  {2.849394379747939, 0.45842242204463923, 0, 0, 0, 0, 0, 0},
  {-6.954028509809101, 2.489845061869568, -10.358996098473584, 0, 0, 0, 0, 0},
  {2.8029986275628964, 0.5072464736228206, -0.3988312541770524, -0.04721187230404641, 0, 0, 0, 0},
  {-7.502846399306121, 2.561846144803919, -11.627539656261098, -0.18268767659942256, 0.030198172008377946, 0, 0, 0},
  {-7.502846399306121, 2.561846144803919, -11.627539656261098, -0.18268767659942256, 0.030198172008377946, 1, 0, 0},
  {-7.502846399306121, 2.561846144803919, -11.627539656261098, -0.18268767659942256, 0.030198172008377946, 1, 1, 0}
};

const double C[8][8] = {
  {0, 0, 0, 0, 0, 0, 0, 0},
  {-14.155112264123755, 0, 0, 0, 0, 0, 0, 0},
  {-17.97296035885952, -2.859693295451294, 0, 0, 0, 0, 0, 0},
  {147.12150275711716, -1.41221402718213, 71.68940251302358, 0, 0, 0, 0, 0},
  {165.43517024871676, -0.4592823456491126, 42.90938336958603, -5.961986721573306, 0, 0, 0, 0},
  {24.854864614690072, -3.0009227002832186, 47.4931110020768, 5.5814197821558125, -0.6610691825249471, 0, 0, 0},
  {30.91273214028599, -3.1208243349937974, 77.79954646070892, 34.28646028294783, -19.097331116725623, -28.087943162872662, 0, 0},
  {37.80277123390563, -3.2571969029072276, 112.26918849496327, 66.9347231244047, -40.06618937091002, -54.66780262877968, -9.48861652309627, 0}
};

// stage times (c) and time-derivative coefficients (d)
const double Ct[8] = {0, 0.6358126895828704, 0.4095798393397535, 
                      0.9769306725060716, 0.4288403609558664, 1, 1, 1};
const double D[8] = {0.21193756319429014, -0.42387512638858027, 
                     -0.3384627126235924, 1.8046452872882734, 
                     2.325825639765069, 0, 0, 0};

// dense output: three vectors from the stages
const double H[3][8] = {
  {25.948786856663858, -2.5579724845846235, 10.433815404888879, -2.3679251022685204, 0.524948541321073, 1.1241088310450404, 0.4272876194431874, -0.17202221070155493},
  {-9.91568850695171, -0.9689944594115154, 3.0438037242978453, -24.495224566215796, 20.176138334709044, 15.98066361424651, -6.789040303419874, -6.710236069923372},
  {11.419903575922262, 2.8879645146136994, 72.92137995996029, 80.12511834622643, -52.072871366152654, -59.78993625266729, -0.15582684282751913, 4.883087185713722}
};

const double SQRT_EPS = 1.4901161193847656e-8;

// LU factorization of a row-major n x n matrix with partial pivoting
bool lu_factor(std::vector<double>& a, std::vector<int>& piv, int n) {
  for(int k = 0; k < n; ++k) {
    int p = k;
    double big = std::fabs(a[k * n + k]);
    for(int i = k + 1; i < n; ++i) {
      if(std::fabs(a[i * n + k]) > big) {
        big = std::fabs(a[i * n + k]);
        p = i;
      }
    }
    piv[k] = p;
    if(big == 0.0 || !std::isfinite(big)) return false;
    if(p != k) {
      for(int j = 0; j < n; ++j) std::swap(a[k * n + j], a[p * n + j]);
    }
    const double inv = 1.0 / a[k * n + k];
    for(int i = k + 1; i < n; ++i) {
      a[i * n + k] *= inv;
      const double m = a[i * n + k];
      if(m != 0.0) {
        for(int j = k + 1; j < n; ++j) a[i * n + j] -= m * a[k * n + j];
      }
    }
  }
  return true;
}

void lu_solve(const std::vector<double>& a, const std::vector<int>& piv, 
              double* b, int n) {
  for(int k = 0; k < n; ++k) {
    if(piv[k] != k) std::swap(b[k], b[piv[k]]);
    for(int i = k + 1; i < n; ++i) b[i] -= a[i * n + k] * b[k];
  }
  for(int k = n - 1; k >= 0; --k) {
    for(int j = k + 1; j < n; ++j) b[k] -= a[k * n + j] * b[j];
    b[k] /= a[k * n + k];
  }
}

} // namespace

RODAS5P::RODAS5P(int neq, const Rcpp::S4& mod) {
  n = neq;
  const size_t nn = static_cast<size_t>(std::max(n, 1));
  W.assign(nn * nn, 0.0);
  J.assign(nn * nn, 0.0);
  K.assign(S * nn, 0.0);
  kc.assign(3 * nn, 0.0);
  yc.assign(nn, 0.0); yold.assign(nn, 0.0); ynew.assign(nn, 0.0);
  ytmp.assign(nn, 0.0); f0.assign(nn, 0.0); ft.assign(nn, 0.0); 
  dT.assign(nn, 0.0);
  piv.assign(nn, 0);
  ylast.assign(nn, 0.0);
  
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
  
  t = 0.0; tn = 0.0; hlast = 0.0; hnext = 0.0; qold = 1e-4;
  have_step = false;
  rho_ = 0.0; hacc_ = 0.0; nstats = 0;
  nst = 0; nrej = 0; nfe = 0; njac = 0;
}

void RODAS5P::setup_tol_vectors(const Rcpp::S4& mod) {
  Rcpp::NumericVector xatol = Rcpp::as<Rcpp::NumericVector>(mod.slot("vec_atol"));
  Rcpp::NumericVector xrtol = Rcpp::as<Rcpp::NumericVector>(mod.slot("vec_rtol"));
  if(static_cast<int>(xatol.size()) != n || static_cast<int>(xrtol.size()) != n) {
    Rcpp::stop("itol is > 1, but atol/rtol vector(s) are not the expected size.");
  }
  atol_.assign(xatol.begin(), xatol.end());
  rtol_.assign(xrtol.begin(), xrtol.end());
}

// Initial step size: Hairer, Norsett & Wanner, Solving ODEs I, II.4; f0 
// must hold f(t, yc)
double RODAS5P::init_h(LSODA_ODE_SYSTEM_TYPE f, double tend, dtype data) {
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
  f(t + h0, ytmp.data(), ft.data(), data);
  ++nfe;
  double d2 = 0;
  for(int j = 0; j < n; ++j) {
    const double e = (ft[j] - f0[j]) / wt(j, yc[j], yc[j]);
    d2 += e * e;
  }
  d2 = std::sqrt(d2 / n) / h0;
  const double m = std::max(d1, d2);
  const double h1 = (m <= 1e-15) ? std::max(1e-6, h0 * 1e-3) 
    : std::pow(0.01 / m, 1.0 / 6.0);
  return std::min(100 * h0, h1);
}

// Forward difference Jacobian and time derivative at (t, yc); f0 must hold 
// f(t, yc). The model is autonomous in the solver's view except for its
// dependence on time, which dT captures.
void RODAS5P::jacobian(LSODA_ODE_SYSTEM_TYPE f, dtype data) {
  ++njac;
  for(int j = 0; j < n; ++j) {
    const double yj = yc[j];
    const double dlt = SQRT_EPS * std::max(std::fabs(yj), 1e-2);
    yc[j] = yj + dlt;
    f(t, yc.data(), ft.data(), data);
    yc[j] = yj;
    for(int i = 0; i < n; ++i) J[i * n + j] = (ft[i] - f0[i]) / dlt;
  }
  const double dt = SQRT_EPS * std::max(std::fabs(t), 1.0);
  f(t + dt, yc.data(), ft.data(), data);
  for(int i = 0; i < n; ++i) dT[i] = (ft[i] - f0[i]) / dt;
  nfe += n + 1;
}

// One step of size h from (t, yc). Returns the scaled error norm, or -1 if 
// the iteration matrix is singular, or -2 if the stages are not finite.
double RODAS5P::attempt(LSODA_ODE_SYSTEM_TYPE f, double h, dtype data) {
  const double hg = h * GAMMA;
  for(int i = 0; i < n; ++i) {
    for(int j = 0; j < n; ++j) W[i * n + j] = -J[i * n + j];
    W[i * n + i] += 1.0 / hg;
  }
  if(!lu_factor(W, piv, n)) return -1;
  
  for(int stage = 0; stage < S; ++stage) {
    double* k = &K[stage * n];
    if(stage == 0) {
      for(int j = 0; j < n; ++j) k[j] = f0[j] + h * D[0] * dT[j];
    } else {
      for(int j = 0; j < n; ++j) {
        double u = yc[j];
        for(int m = 0; m < stage; ++m) u += A[stage][m] * K[m * n + j];
        ytmp[j] = u;
      }
      f(t + Ct[stage] * h, ytmp.data(), ft.data(), data);
      ++nfe;
      for(int j = 0; j < n; ++j) {
        double r = ft[j] + h * D[stage] * dT[j];
        for(int m = 0; m < stage; ++m) r += (C[stage][m] / h) * K[m * n + j];
        k[j] = r;
      }
    }
    lu_solve(W, piv, k, n);
  }
  
  // The new solution is yc + sum(b_i k_i) with b = (A[7][0..6], 1) and the 
  // error estimate is the last stage
  double err2 = 0;
  for(int j = 0; j < n; ++j) {
    double u = yc[j];
    for(int m = 0; m < S - 1; ++m) u += A[S - 1][m] * K[m * n + j];
    const double last = K[(S - 1) * n + j];
    u += last;
    ynew[j] = u;
    const double s = wt(j, yc[j], u);
    err2 += (last / s) * (last / s);
  }
  const double err = std::sqrt(err2 / n);
  return std::isfinite(err) ? err : -2;
}

// Magnitude of the dominant eigenvalue of J by a few power iterations
double RODAS5P::power_rho() {
  double nrm = 0;
  for(int j = 0; j < n; ++j) {
    ytmp[j] = 1.0 + 0.1 * j;
    nrm += ytmp[j] * ytmp[j];
  }
  nrm = std::sqrt(nrm);
  for(int j = 0; j < n; ++j) ytmp[j] /= nrm;
  double rho = 0;
  for(int it = 0; it < 4; ++it) {
    double s = 0;
    for(int i = 0; i < n; ++i) {
      double w = 0;
      for(int j = 0; j < n; ++j) w += J[i * n + j] * ytmp[j];
      ft[i] = w;
      s += w * w;
    }
    rho = std::sqrt(s);
    if(rho == 0.0 || !std::isfinite(rho)) return 0.0;
    for(int i = 0; i < n; ++i) ytmp[i] = ft[i] / rho;
  }
  return rho;
}

void RODAS5P::interp(double tout, double* y) const {
  const double th = (tout - tn) / hlast;
  const double th1 = 1.0 - th;
  for(int j = 0; j < n; ++j) {
    y[j] = th1 * yold[j] + th * (yc[j] + th1 * (kc[j] + 
      th * (kc[n + j] + th * kc[2 * n + j])));
  }
}

void RODAS5P::update(LSODA_ODE_SYSTEM_TYPE f, std::vector<double>& y, 
                     double tfrom, double tout, int* istate, bool land, 
                     dtype data) {
  
  if(n < 1 || tfrom == tout) return;
  
  // Restart if told to or if the state was changed behind our back
  if(*istate == 1 || !have_step || 
     std::memcmp(y.data(), ylast.data(), n * sizeof(double)) != 0) {
    std::copy(y.begin(), y.end(), yc.begin());
    t = tfrom;
    f(t, yc.data(), f0.data(), data);
    ++nfe;
    have_step = false;
    for(int j = 0; j < n; ++j) {
      if(!std::isfinite(f0[j]) || !std::isfinite(yc[j])) {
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
    
    // An earlier step may already cover tout. After an accepted step yc 
    // holds the state at its end and yold the state at its start.
    if(tout <= t) {
      if(have_step && tout < t - 1e-12 * std::fabs(t)) {
        interp(tout, y.data());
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
    
    // f at the start of the step (not available from the previous step)
    if(have_step) {
      f(t, yc.data(), f0.data(), data);
      ++nfe;
    }
    
    double h = hnext;
    bool truncated = false;
    if(hmax > 0) h = std::min(h, hmax);
    if(land) {
      const double rem = tout - t;
      if(rem <= h) {
        h = rem;
        truncated = true;
      } else if(rem < 2 * h) {
        h = 0.5 * rem; // avoid a tiny last step
        truncated = true;
      }
    }
    
    jacobian(f, data);
    
    int bad = 0; // 1 = singular iteration matrix, 2 = non-finite stages
    for(;;) { // step attempts
      
      if(!std::isfinite(h) || t + h == t || h < hmin) {
        *istate = bad == 1 ? -11 : (bad == 2 ? -10 : -2);
        return;
      }
      
      const double err = attempt(f, h, data);
      
      if(err >= 0 && err <= 1.0) { // accept
        ++nst;
        // PI controller, same constants as TSIT5 (order 5)
        const double q11 = std::pow(std::max(err, 1e-10), 0.14);
        double q = q11 / std::pow(qold, 0.08);
        q = std::min(5.0, std::max(0.1, q / 0.9));
        qold = std::max(err, 1e-4);
        if(!truncated) {
          const double r = power_rho();
          const double ha = h * std::pow(std::max(err, 1e-6), -0.2);
          rho_ = (nstats == 0) ? r : 0.7 * rho_ + 0.3 * r;
          hacc_ = (nstats == 0) ? ha : 0.7 * hacc_ + 0.3 * ha;
          ++nstats;
        }
        const double hnew = h / q;
        hnext = truncated ? std::max(hnext, hnew) : hnew;
        
        // dense output vectors, from the stages
        for(int r = 0; r < 3; ++r) {
          for(int j = 0; j < n; ++j) {
            double s = 0;
            for(int i = 0; i < S; ++i) s += H[r][i] * K[i * n + j];
            kc[r * n + j] = s;
          }
        }
        tn = t;
        hlast = h;
        t += h;
        // yold <- start of step; yc <- end of step
        std::swap(yold, yc);
        std::swap(yc, ynew);
        have_step = true;
        break;
      }
      
      ++nrej;
      if(err == -1) {
        bad = 1;
        h *= 0.2;
      } else if(err == -2) {
        bad = 2;
        h *= 0.2;
      } else {
        bad = 0;
        h *= std::max(0.2, 0.9 * std::pow(err, -0.2));
      }
      truncated = false;
      hnext = h;
    }
  }
}
