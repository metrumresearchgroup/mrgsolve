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
 * @file EXPM.cpp
 *
 * Linear system solver for advan 5, the general linear model ($PLUGIN lincmt); see EXPM.h.
 */

#include <algorithm>
#include <cmath>
#include <cstring>
#include <vector>
#include "RcppInclude.h"
#include "odeproblem.h"
#include "EXPM.h"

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

// Advances with a matrix after which a decomposition has paid for itself. 
// Measured end to end with the cache and bookkeeping (sparse designs with a 
// different matrix per ID, n = 3 and 4): decomposing at the second advance is 
// much faster than never decomposing from 8 records per matrix, about even at 
// 4-5, and slightly slower at 4. The standalone cost of eig_gen plus the 
// inverse suggested 4 to 10 depending on n, but an advance with the exponential 
// costs more in the solver than on its own, so it is the same for all n.
static inline int break_even(const int) {
  return 5;
}

// Advances to wait before decomposing a matrix. A matrix that is replaced after
// a few advances (sparse sampling, covariates that change often) never pays for 
// the decomposition, so we follow the average number of advances each recent 
// matrix got: with no history wait for the break even; if the matrices live 
// well past break even decompose at once; otherwise only decompose a matrix 
// that has already been used far longer than usual.
static inline int eig_after(const int n, const double run_avg) {
  const int b = break_even(n);
  if(run_avg < 0) return b;
  if(run_avg >= 1.25 * b) return 1;
  return 3 * b;
}
// Smallest reciprocal condition number of the eigenvector matrix we accept; 
// the error in the solution is about 1e-16 / rcond, so this keeps it near 1e-13. 
// Defective or nearly defective matrices (e.g., ka = k10 or within 0.1%) fail 
// this and use the matrix exponential. For 30% IIV on the usual pk parameters 
// fewer than 0.1% of matrices fail it, and the speed is the same as at 1e-6.
static const double EIG_MIN_RCOND = 1e-3;

EXPM::EXPM(int neq) : n(neq) {
  // Generic test vectors, with no simple relation to the coefficients of a 
  // model. A round vector can sit on the hyperplane where a changed 
  // coefficient has no effect on f (e.g., the equilibrium of a reversible 
  // exchange).
  tvec.resize((size_t)NVEC * n);
  for(int k = 0; k < NVEC; ++k) {
    for(int i = 0; i < n; ++i) {
      tvec[(size_t)k * n + i] = 
        1.5 + 3.7 * std::fabs(std::sin(12.9898 * (i + 1) + 4.1 * k));
    }
  }
}

/**
 * Advance a linear system, dxdt = A y + R, with the matrix exponential.
 * 
 * A and Rm (the part of R from the model code) are found by evaluating the 
 * $ODE function without the infusion rate: Rm = f(0) and column j of A is
 * f(e_j) - f(0). The infusion rate R0 is added back at each advance. The system must be linear
 * in y.
 *
 * The matrix is probed at every advance and compared with the one in use; 
 * a new matrix is checked for linearity with one more evaluation at a generic
 * vector. The decomposition and the cached exponential are kept as long as 
 * the probe is identical.
 *
 * Once a matrix has been used for several advances it is decomposed 
 * (A = V L V^-1) so an advance is a few small matrix-vector products (real 
 * arithmetic when the eigenvalues are real); if the decomposition is not well 
 * conditioned the matrix exponential of the augmented matrix [A R; 0 0] * dt
 * is used, and the last one is reused when both the matrix and dt are the 
 * same.
 */
void EXPM::update(odeproblem* prob, double tfrom, double tto) {
  const int m = n + 1;
  const double dt = tto - tfrom;
  double t = tfrom;
  work.resize(5 * n);
  double* y = work.data();
  double* f0 = y + n;
  double* f = f0 + n;
  double* v = f + n;   // test vector
  double* w = v + n;
  // A test vector that changes with each check
  std::copy_n(tvec.data() + (size_t)(nchecks++ % NVEC) * n, n, v);
  
  // The $ODE function without the infusion rate; only the On/Off flag is 
  // applied
  auto model_derivs = [&](double* yy, double* out) {
    prob->call_derivs_no_infusion(&t, yy, out);
  };
  
  // Is f(v) = A v + Rm for a freshly probed matrix? This is the linearity 
  // check; the tolerance is relative to the size of the terms in each row 
  // (not to 1), so a model with small coefficients is checked at its own scale
  auto is_linear = [&](const double* M) {
    model_derivs(v, f);
    for(int i = 0; i < n; ++i) {
      double expect = M[i * m + n];
      double scale = std::fabs(expect);
      for(int j = 0; j < n; ++j) {
        const double term = M[i * m + j] * v[j];
        expect += term;
        scale += std::fabs(term);
      }
      const double got = f[i];
      scale = std::max(scale, std::fabs(got));
      if(!(std::fabs(got - expect) <= 1e-9 * scale)) return false;
    }
    return true;
  };
  
  // The matrix is probed at every advance and compared with the one in use. 
  // A single evaluation at one vector can't prove the matrix is the same: 
  // the change can fall where f(v) can't see it (a coefficient that is tiny
  // at the scale of the probe, but not at the scale of the amounts, or an 
  // exchange at equilibrium at v). The decomposition and the cached 
  // exponential are kept when the probe is identical.
  tmp.assign(m * m, 0.0);
  double* P = tmp.data();
  for(int i = 0; i < n; ++i) y[i] = 0.0;
  model_derivs(y, f0);
  for(int j = 0; j < n; ++j) {
    y[j] = 1.0;
    model_derivs(y, f);
    y[j] = 0.0;
    for(int i = 0; i < n; ++i) P[i * m + j] = f[i] - f0[i];
  }
  for(int i = 0; i < n; ++i) P[i * m + n] = f0[i];
  if(mat.size() != tmp.size() || 
     std::memcmp(mat.data(), tmp.data(), tmp.size() * sizeof(double)) != 0) {
    if(!is_linear(P)) {
      mat.clear();
      Rcpp::stop("[mrgsolve] the model is not linear in the compartments; "
               "the expm solver requires a linear system; use "
               "solver = \"lsoda\" for this model.");
    }
    mat.swap(tmp);
    if(uses > 0) run_avg = run_avg < 0 ? uses : 0.5 * (run_avg + uses);
    uses = 0;
    eig_tried = false;
    eig_ok = false;
    e_w.clear();
    e_dt = -1.0;
    key_dt = -1.0;
  }
  ++uses;
  const double* M = mat.data();
  
  if(!eig_tried && uses > eig_after(n, run_avg)) {
    eig_tried = true;
    arma::mat A(n, n);
    for(int i = 0; i < n; ++i) {
      for(int j = 0; j < n; ++j) A(i, j) = M[i * m + j];
    }
    arma::cx_vec lam;
    arma::cx_mat V;
    bool ok = A.is_finite() && arma::eig_gen(lam, V, A);
    // rcond(V) = 1 / (||V||_1 ||V^-1||_1) once the inverse is in hand
    if(ok) {
      eig_real = arma::all(arma::imag(lam) == 0.0) && 
        arma::all(arma::vectorise(arma::imag(V)) == 0.0);
      if(eig_real) {
        arma::mat Vr = arma::real(V), Vir;
        ok = arma::inv(Vir, Vr) && 
          1.0 / (arma::norm(Vr, 1) * arma::norm(Vir, 1)) > EIG_MIN_RCOND;
        if(ok) {
          e_lr.resize(n);
          e_Vr.resize(n * n);
          e_Vir.resize(n * n);
          for(int i = 0; i < n; ++i) {
            e_lr[i] = lam[i].real();
            for(int j = 0; j < n; ++j) {
              e_Vr[i * n + j] = Vr(i, j);
              e_Vir[i * n + j] = Vir(i, j);
            }
          }
        }
      } else {
        arma::cx_mat Vi;
        ok = arma::inv(Vi, V) && 
          1.0 / (arma::norm(V, 1) * arma::norm(Vi, 1)) > EIG_MIN_RCOND;
        if(ok) {
          e_lam.assign(lam.begin(), lam.end());
          e_V.resize(n * n);
          e_Vi.resize(n * n);
          for(int i = 0; i < n; ++i) {
            for(int j = 0; j < n; ++j) {
              e_V[i * n + j] = V(i, j);
              e_Vi[i * n + j] = Vi(i, j);
            }
          }
        }
      }
    }
    eig_ok = ok;
  }
  
  if(eig_ok) {
    // y(dt) = V (e^{L dt} c + dt phi1(L dt) d), c = V^-1 y, d = V^-1 R; d 
    // only changes when an infusion starts or stops
    for(int i = 0; i < n; ++i) w[i] = M[i * m + n] + prob->R0[i] * prob->On[i];
    const bool same_w = e_w.size() == (size_t)n && 
      std::memcmp(e_w.data(), w, n * sizeof(double)) == 0;
    if(eig_real) {
      if(!same_w) {
        e_dr.resize(n);
        for(int k = 0; k < n; ++k) {
          double dk = 0.0;
          for(int j = 0; j < n; ++j) dk += e_Vir[k * n + j] * w[j];
          e_dr[k] = dk;
        }
        e_w.assign(w, w + n);
      }
      if(e_dt != dt) {
        e_exr.resize(n);
        e_phr.resize(n);
        for(int k = 0; k < n; ++k) {
          const double z = e_lr[k] * dt;
          e_exr[k] = std::exp(z);
          e_phr[k] = dt * phi1(z);
        }
        e_dt = dt;
      }
      e_outr.resize(n);
      for(int k = 0; k < n; ++k) {
        double ck = 0.0;
        for(int j = 0; j < n; ++j) ck += e_Vir[k * n + j] * prob->Y[j];
        e_outr[k] = e_exr[k] * ck + e_phr[k] * e_dr[k];
      }
      for(int i = 0; i < n; ++i) {
        double sum = 0.0;
        for(int k = 0; k < n; ++k) sum += e_Vr[i * n + k] * e_outr[k];
        f[i] = sum;
      }
    } else {
      typedef std::complex<double> cd;
      if(!same_w) {
        e_d.resize(n);
        for(int k = 0; k < n; ++k) {
          cd dk = 0.0;
          for(int j = 0; j < n; ++j) dk += e_Vi[k * n + j] * w[j];
          e_d[k] = dk;
        }
        e_w.assign(w, w + n);
      }
      if(e_dt != dt) {
        e_ex.resize(n);
        e_ph.resize(n);
        for(int k = 0; k < n; ++k) {
          const cd z = e_lam[k] * dt;
          e_ex[k] = std::exp(z);
          e_ph[k] = dt * phi1(z);
        }
        e_dt = dt;
      }
      e_out.resize(n);
      for(int k = 0; k < n; ++k) {
        cd ck = 0.0;
        for(int j = 0; j < n; ++j) ck += e_Vi[k * n + j] * prob->Y[j];
        e_out[k] = e_ex[k] * ck + e_ph[k] * e_d[k];
      }
      for(int i = 0; i < n; ++i) {
        cd sum = 0.0;
        for(int k = 0; k < n; ++k) sum += e_V[i * n + k] * e_out[k];
        f[i] = sum.real();
      }
    }
    for(int i = 0; i < n; ++i) prob->Y[i] = f[i];
    prob->init_derivs(tto);
    return;
  }
  
  // Matrix exponential of [A R; 0 0] * dt; reused if matrix and dt are the same
  xaug.assign(M, M + m * m);
  double* X = xaug.data();
  for(int i = 0; i < n; ++i) X[i * m + n] += prob->R0[i] * prob->On[i];
  const bool hit = key_dt == dt && key.size() == (size_t)(m * m) && 
    std::memcmp(key.data(), X, m * m * sizeof(double)) == 0;
  if(!hit) {
    ecache.resize(m * m);
    bool ok = false;
    if(m <= EXPM_MAX) {
      double Z[EXPM_MAX * EXPM_MAX];
      for(int k = 0; k < m * m; ++k) Z[k] = X[k] * dt;
      ok = expm_small(Z, m, ecache.data());
    } else {
      arma::mat A(m, m), E;
      for(int i = 0; i < m; ++i) {
        for(int j = 0; j < m; ++j) A(i, j) = X[i * m + j] * dt;
      }
      ok = arma::expmat(E, A);
      if(ok) {
        for(int i = 0; i < m; ++i) {
          for(int j = 0; j < m; ++j) ecache[i * m + j] = E(i, j);
        }
      }
    }
    if(!ok) {
      key_dt = -1.0;
      Rcpp::stop("[mrgsolve] matrix exponential failed; check rate constants.");
    }
    key = xaug;
    key_dt = dt;
  }
  const double* E = ecache.data();
  for(int i = 0; i < n; ++i) {
    double sum = E[i * m + n];
    for(int j = 0; j < n; ++j) sum += E[i * m + j] * prob->Y[j];
    f[i] = sum;
  }
  for(int i = 0; i < n; ++i) prob->Y[i] = f[i];
  prob->init_derivs(tto);
}
