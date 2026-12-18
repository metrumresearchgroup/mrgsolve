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
 * Chooses between TSIT5 (non-stiff) and RODAS5P (stiff) while a simulation
 * runs, and fails over to the other solver if one gives up. Switches happen
 * only at record boundaries; the new solver restarts from the current state.
 *
 * Starts with TSIT5, which is the cheapest per step. Two things move it:
 *
 *  - TSIT5 -> RODAS5P: when TSIT5 steps sit at its stability limit
 *    (h * rho near 3, where rho is the largest eigenvalue magnitude), RODAS5P
 *    gets a trial of a few spans between restarts (doses). The work measured
 *    per unit of simulated time is compared with TSIT5's; RODAS5P is kept
 *    only if it needs clearly less. A failed trial is not repeated for a
 *    while (backoff). The error estimate of a stability-limited TSIT5 does not
 *    say what step accuracy would allow, so measured work is used instead.
 *  - RODAS5P -> TSIT5: when the step RODAS5P takes for accuracy, scaled to 
 *    what TSIT5 could do, would be stable for TSIT5.
 *
 * If a solver fails (too many steps, step size underflow, ...), the other one
 * gets the interval. Whatever is learned is kept across individuals.
 */

#ifndef AUTO_H
#define AUTO_H

#include "TSIT5.h"
#include "RODAS5P.h"

class AUTO {
public:
  AUTO(TSIT5* tsit5, RODAS5P* rodas5p, int neq);
  
  /// Same arguments as TSIT5::update(). Leaves *istate negative only if both
  /// solvers failed.
  void update(LSODA_ODE_SYSTEM_TYPE f, std::vector<double>& y, double tfrom,
              double tout, int* istate, bool land, dtype data);
  
  /// Start of a new individual; the learned choice is kept
  void reset();
  
  const char* current_name() const {return cur == 0 ? "tsit5" : "rodas5p";}
  
  long switches; ///< times the solver was changed on the stiffness estimate
  long failovers; ///< times the solver was changed because one failed
  
private:
  TSIT5* ts;
  RODAS5P* ro;
  int n;
  int cur;           ///< 0 = tsit5, 1 = rodas5p
  long steps_at_switch;
  double la_r;       ///< rodas5p linear algebra per step, in derivative evaluations
  bool probing;      ///< rodas5p is on trial
  long spans;        ///< restarts since the last switch
  long cooldown;     ///< restarts before another trial is allowed
  long backoff;      ///< cooldown after the next failed trial
  double work_acc[2]; ///< decayed work done by each solver
  double time_acc[2]; ///< decayed simulated time covered by each solver
  double t_rate;     ///< tsit5 work per unit time when the trial began
  
  double work(int which) const;
  void run(int which, LSODA_ODE_SYSTEM_TYPE f, std::vector<double>& y,
           double tfrom, double tout, int* istate, bool land, dtype data);
  void consider();
  void switch_to(int which);
  void restart_seen();
};

#endif
