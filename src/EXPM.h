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
 * @file EXPM.h
 *
 * Solver for linear systems, dxdt = A y + R, used when advan is 5 
 * ($PLUGIN lincmt). Owned by SolverSet; odeproblem only calls update().
 */

#ifndef EXPM_H
#define EXPM_H

#include <vector>
#include <complex>

class odeproblem;

class EXPM {
public:
  explicit EXPM(int neq);
  
  /// Advance prob->Y from tfrom to tto; sets the derivatives at tto
  void update(odeproblem* prob, double tfrom, double tto);
  
private:
  int n; ///< number of compartments
  
  // The probed matrix [A Rm; 0 0] (row-major, (n + 1)^2) without infusions; 
  // it is kept as long as the probe at the next advance is identical
  std::vector<double> mat;
  static const int NVEC = 16; ///< number of test vectors
  std::vector<double> tvec;   ///< NVEC test vectors of length n
  unsigned nchecks = 0;  ///< number of test vectors used so far
  std::vector<double> tmp; ///< scratch for a new probe
  int uses = 0;        ///< advances since mat was probed
  double run_avg = -1.0; ///< running average of advances per matrix; < 0 if none yet
  
  // Eigendecomposition of A, made after a few advances with the same mat
  bool eig_tried = false; ///< decomposition attempted for mat
  bool eig_ok = false;    ///< decomposition usable for mat
  bool eig_real = false;  ///< eigenvalues and vectors are real
  std::vector<std::complex<double>> e_lam, e_V, e_Vi, e_d, e_out; ///< complex case
  std::vector<double> e_lr, e_Vr, e_Vir, e_dr, e_outr;            ///< real case
  std::vector<double> e_w; ///< Rm + R0 that e_d / e_dr were made from
  double e_dt = -1.0;      ///< dt that e_ex / e_ph were made for
  std::vector<double> e_exr, e_phr;                    ///< exp(z), dt phi1(z); real
  std::vector<std::complex<double>> e_ex, e_ph;        ///< same; complex
  
  // Last matrix exponential, used when there is no usable decomposition
  std::vector<double> xaug;   ///< augmented matrix with the current R0
  std::vector<double> key;    ///< xaug of the cached exponential
  std::vector<double> ecache; ///< cached exponential
  double key_dt = -1.0;       ///< dt of the cached exponential
  
  std::vector<double> work;   ///< scratch space
};

#endif
