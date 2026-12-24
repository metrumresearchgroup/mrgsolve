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
 * for the requested advan are created: 
 *
 *  - lsoda: LSODA
 *  - tsit54: TSIT54
 *  - vern76: VERN76
 *  - expm: EXPM (linear systems; advan 5 or 105, general linear)
 *
 * odeproblem holds a (non-owning) pointer to the set and dispatches on advan;
 * everything about creating, wiring, resetting, and reporting lives here.
 */

#ifndef SOLVERSET_H
#define SOLVERSET_H

#include <memory>
#include <string>
#include "LSODA.h"
#include "TSIT54.h"
#include "VERN76.h"
#include "EXPM.h"
#include "odeproblem.h"

//! Solver used when advan is 13 (lsoda), 54 (tsit54), 76 (vern76), or 5/105 (expm)
enum class SolverType {lsoda, tsit54, vern76, expm};

class SolverSet {
public:
  /// 54 -> tsit54, 76 -> vern76, 5/105 -> expm, anything else -> lsoda
  SolverSet(int advan, int neq, const Rcpp::S4& mod);
  
  /// Start of a new individual
  void newid();
  
  /// Verbose summary at the end of a run: accepted steps for tsit54 and vern76
  void report() const;
  
  SolverType type;
  std::unique_ptr<LSODA>  lsoda;  ///< lsoda
  std::unique_ptr<TSIT54> tsit54; ///< tsit54
  std::unique_ptr<VERN76> vern76; ///< vern76
  std::unique_ptr<EXPM>   expm;   ///< expm
};

#endif
