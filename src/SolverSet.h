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
 * @file SolverSet.h
 *
 * Owns the ODE solver objects for one simulation run. Only the solvers needed
 * for the requested SolverType are created: 
 *
 *  - lsoda: LSODA
 *  - tsit5: TSIT5
 *  - vern7: VERN7
 *
 * odeproblem holds a (non-owning) pointer to the set and dispatches on the 
 * SolverType; everything about creating, wiring, resetting, and reporting 
 * lives here.
 */

#ifndef SOLVERSET_H
#define SOLVERSET_H

#include <memory>
#include <string>
#include "LSODA.h"
#include "TSIT5.h"
#include "VERN7.h"
#include "odeproblem.h"

class SolverSet {
public:
  SolverSet(SolverType type, int neq, const Rcpp::S4& mod);
  
  /// Start of a new individual
  void newid();
  
  /// Verbose summary at the end of a run: accepted steps for tsit5 and vern7
  void report() const;
  
  SolverType type;
  std::unique_ptr<LSODA> lsoda;   ///< lsoda
  std::unique_ptr<TSIT5> tsit5;   ///< tsit5
  std::unique_ptr<VERN7> vern7;   ///< vern7
};

#endif
