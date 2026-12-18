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
 * @file AUTO.h
 *
 * Chooses between TSIT5 (non-stiff) and LSODA while a simulation runs. 
 * Switches happen only at record boundaries; the new solver restarts from the
 * current state.
 *
 * Starts with TSIT5, which is the cheaper of the two when the problem is not
 * stiff. Whenever a solver is being compared with the other, the work it does
 * (derivative evaluations plus linear algebra) per unit of simulated time is 
 * measured over a few restarts (doses) and the cheaper one is kept:
 *
 *  - TSIT5 -> LSODA: when TSIT5's steps sit at its stability limit (h * rho 
 *    near 3, rho the largest eigenvalue magnitude), LSODA gets a trial. 
 *  - LSODA -> TSIT5: from time to time, TSIT5 gets a trial. A trial that goes
 *    badly (TSIT5 runs out of steps) ends at once and LSODA takes the interval.
 *
 * A failed trial is not repeated for a while (backoff, doubling). If a solver
 * fails on an interval the other one gets it from the same state. Whatever is
 * learned is kept across individuals.
 */

#ifndef AUTO_H
#define AUTO_H

#include "TSIT5.h"
#include "LSODA.h"

class AUTO {
public:
  AUTO(TSIT5* tsit5, LSODA* lsoda, int neq);
  
  /// Same arguments as TSIT5::update(), plus the workspace lsoda needs. 
  /// Leaves *istate negative (lsoda's code) only if both solvers failed.
  void update(LSODA_ODE_SYSTEM_TYPE f, std::vector<double>& y, 
              std::vector<double>& yout, double tfrom, double tout, 
              int* istate, bool land, dtype data);
  
  /// Start of a new individual; the learned choice is kept
  void reset();
  
  const char* current_name() const {return cur == 0 ? "tsit5" : "lsoda";}
  
  long lsoda_steps; ///< steps taken by lsoda while in auto
  long switches;    ///< times the solver was changed on a comparison
  long failovers;   ///< times the solver was changed because one failed
  
private:
  TSIT5* ts;
  LSODA* ls;
  int n;
  int cur;            ///< 0 = tsit5, 1 = lsoda
  long steps_at_switch;
  double la_scale;    ///< lsoda linear algebra, in derivative evaluations
  bool probing;       ///< the current solver is on trial
  double base_rate;   ///< work per time of the solver being compared with
  long spans;         ///< restarts since the last switch
  long cooldown;      ///< restarts before another trial is allowed
  long backoff;       ///< cooldown after the next failed trial
  int budget;         ///< steps tsit5 may take in one call
  int trial_budget;   ///< ... while it is on trial
  double work_acc[2]; ///< decayed work done by each solver
  double time_acc[2]; ///< decayed simulated time covered by each solver
  
  double effective(int which) const;
  void run(int which, LSODA_ODE_SYSTEM_TYPE f, std::vector<double>& y,
           std::vector<double>& yout, double tfrom, double tout, int* istate,
           bool land, dtype data);
  void consider();
  void switch_to(int which);
  void trial(int which);
};

#endif
