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

SolverSet::SolverSet(SolverType type_, int neq, const Rcpp::S4& mod) {
  type = type_;
  switch(type) {
  case SolverType::lsoda:
    lsoda.reset(new LSODA(neq, mod));
    break;
  case SolverType::tsit5:
    tsit5.reset(new TSIT5(neq, mod));
    break;
  case SolverType::vern7:
    vern7.reset(new VERN7(neq, mod));
    break;
  }
}

void SolverSet::newid() {
  // lsoda restarts through istate; the others keep step size history
  switch(type) {
  case SolverType::lsoda: break;
  case SolverType::tsit5: tsit5->reset(); break;
  case SolverType::vern7: vern7->reset(); break;
  }
}

void SolverSet::report() const {
  switch(type) {
  case SolverType::lsoda: break;
  case SolverType::tsit5:
    say("[mrgsolve] solver = tsit5; accepted steps: " << tsit5->nst);
    break;
  case SolverType::vern7:
    say("[mrgsolve] solver = vern7; accepted steps: " << vern7->nst);
    break;
  }
}
