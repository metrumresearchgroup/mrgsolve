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

#include "SolverSet.h"
#include "mrgsolve.h"

#define say(a) Rcpp::Rcout << a << std::endl;

SolverSet::SolverSet(int advan, int neq, const Rcpp::S4& mod) {
  switch(advan) {
  case 54: type = SolverType::tsit54; break;
  case 76: type = SolverType::vern76; break;
  case EXPM::direct_advan:
  case 5:  type = SolverType::expm;   break;
  default: type = SolverType::lsoda; // 13, and closed-form models (unused)
  }
  switch(type) {
  case SolverType::lsoda:
    lsoda.reset(new LSODA(neq, mod));
    break;
  case SolverType::tsit54:
    tsit54.reset(new TSIT54(neq, mod));
    break;
  case SolverType::vern76:
    vern76.reset(new VERN76(neq, mod));
    break;
  case SolverType::expm:
    expm.reset(new EXPM(neq, advan != EXPM::direct_advan));
    break;
  }
}

void SolverSet::newid() {
  // LSODA restarts through istate. The explicit solvers reset their step history here.
  switch(type) {
  case SolverType::lsoda: break;
  case SolverType::expm: break; // the matrix is probed at every advance
  case SolverType::tsit54: tsit54->reset(); break;
  case SolverType::vern76: vern76->reset(); break;
  }
}

void SolverSet::report() const {
  switch(type) {
  case SolverType::lsoda: break;
  case SolverType::expm: break;
  case SolverType::tsit54:
    say("[mrgsolve] solver = tsit; accepted steps: " << tsit54->nst);
    break;
  case SolverType::vern76:
    say("[mrgsolve] solver = vern; accepted steps: " << vern76->nst);
    break;
  }
}
