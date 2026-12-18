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

#include <algorithm>
#include <cmath>
#include "AUTO.h"

namespace {

// tsit5 is stable for h * rho up to about this
const double STAB = 3.0;

// tsit5 counts as stability-limited above this fraction of STAB
const double STIFF_FRACTION = 0.8;

// lsoda costs this much more time than tsit5 for the same number of 
// derivative evaluations (restarts, bookkeeping); about 1.5 in benchmarks
const double LSODA_COST = 1.5;

// A solver must look this much cheaper than the other to be kept
const double MARGIN = 1.2;

// Restarts with the current solver before a change is considered
const long MIN_SPANS = 1;

// Restarts that make up a trial
const long TRIAL_SPANS = 3;

// Steps with tsit5 before its step statistics are trusted
const long DWELL = 10;

// Restarts to wait after the first failed trial; doubles each time, capped
const long BACKOFF_START = 10;
const long BACKOFF_MAX = 2560;

// tsit5 gives up after this many steps in one call so that a stiff stretch 
// is handed to lsoda quickly
const int TSIT5_BUDGET = 2000;

// ... and after this many while it is on trial, so a bad trial ends quickly
const int TSIT5_TRIAL_BUDGET = 200;

} // namespace

AUTO::AUTO(TSIT5* tsit5, LSODA* lsoda, int neq) {
  ts = tsit5;
  ls = lsoda;
  n = neq;
  cur = 0;
  lsoda_steps = 0;
  switches = 0;
  failovers = 0;
  steps_at_switch = 0;
  la_scale = 1.0 / 60.0; // a call of a small model costs on the order of 60 flops
  probing = false;
  base_rate = 0.0;
  spans = 0;
  cooldown = 0;
  backoff = BACKOFF_START;
  work_acc[0] = work_acc[1] = 0.0;
  time_acc[0] = time_acc[1] = 0.0;
  budget = std::min(ts->Maxsteps, TSIT5_BUDGET);
  trial_budget = std::min(ts->Maxsteps, TSIT5_TRIAL_BUDGET);
  ts->Maxsteps = budget;
}

void AUTO::reset() {
  ts->reset();
}

// Work per unit time, in tsit5 derivative evaluations, from the history
double AUTO::effective(int which) const {
  if(time_acc[which] <= 0) return 0.0;
  const double rate = work_acc[which] / time_acc[which];
  return which == 1 ? LSODA_COST * rate : rate;
}

void AUTO::switch_to(int which) {
  cur = which;
  spans = 0;
  steps_at_switch = ts->nst;
  if(which == 0) ts->clear_stats();
  work_acc[which] = 0.0;
  time_acc[which] = 0.0;
}

// Start a trial of `which`, remembering what the other one has been costing
void AUTO::trial(int which) {
  base_rate = effective(1 - which);
  switch_to(which);
  probing = true;
  ++switches;
}

void AUTO::consider() {
  
  // Judge a trial after a few restarts
  if(probing) {
    if(spans < TRIAL_SPANS || time_acc[cur] <= 0) return;
    probing = false;
    if(effective(cur) * MARGIN < base_rate) {
      backoff = BACKOFF_START; // keep it
    } else {
      switch_to(1 - cur);
      cooldown = backoff;
      backoff = std::min(backoff * 2, BACKOFF_MAX);
      ++switches;
    }
    return;
  }
  
  if(spans < MIN_SPANS || cooldown > 0) return;
  
  if(cur == 0) {
    // tsit5 at its stability limit: see whether lsoda does better
    if(!ts->have_stats() || ts->nst - steps_at_switch < DWELL) return;
    if(ts->stab_ratio() < STIFF_FRACTION * STAB) return;
    trial(1);
  } else {
    // on lsoda: tsit5 may have become the better choice
    trial(0);
  }
}

void AUTO::run(int which, LSODA_ODE_SYSTEM_TYPE f, std::vector<double>& y,
               std::vector<double>& yout, double tfrom, double tout, 
               int* istate, bool land, dtype data) {
  if(which == 0) {
    const double w0 = static_cast<double>(ts->nfe);
    ts->update(f, y, tfrom, tout, istate, land, data);
    if(*istate >= 0) {
      work_acc[0] += static_cast<double>(ts->nfe) - w0;
      time_acc[0] += tout - tfrom;
    }
    return;
  }
  // lsoda's counters start over at a restart
  const bool fresh = *istate == 1;
  const double nst0 = fresh ? 0.0 : static_cast<double>(ls->stat_nst());
  const double nfe0 = fresh ? 0.0 : static_cast<double>(ls->stat_nfe());
  const double nje0 = fresh ? 0.0 : static_cast<double>(ls->stat_nje());
  double t = tfrom;
  ls->lsoda_update(f, n, y, yout, &t, tout, istate, data);
  if(*istate >= 0) {
    const double dnst = static_cast<double>(ls->stat_nst()) - nst0;
    const double dnfe = static_cast<double>(ls->stat_nfe()) - nfe0;
    const double dnje = static_cast<double>(ls->stat_nje()) - nje0;
    const double nd = static_cast<double>(n);
    // two linear solves per step and a factorization per Jacobian
    work_acc[1] += dnfe + (dnst * 2.0 * nd * nd + dnje * nd * nd * nd / 3.0) * la_scale;
    time_acc[1] += tout - tfrom;
    lsoda_steps += static_cast<long>(dnst);
  }
}

void AUTO::update(LSODA_ODE_SYSTEM_TYPE f, std::vector<double>& y, 
                  std::vector<double>& yout, double tfrom, double tout, 
                  int* istate, bool land, dtype data) {
  
  if(n < 1 || tfrom == tout) return;
  
  if(*istate == 1) {
    ++spans;
    if(cooldown > 0) --cooldown;
    work_acc[cur] *= 0.9; // let old history fade
    time_acc[cur] *= 0.9;
  }
  
  const int before = cur;
  consider();
  if(cur != before) *istate = 1; // the new solver starts from y
  ts->Maxsteps = (cur == 0 && probing) ? trial_budget : budget;
  
  run(cur, f, y, yout, tfrom, tout, istate, land, data);
  
  if(*istate < 0) {
    // The other solver gets a turn from the same state; y is unchanged by a
    // failed call. Keep lsoda's code in case both fail.
    const int code = (cur == 1) ? *istate : 0;
    const int other = 1 - cur;
    const bool was_probing = probing;
    probing = false;
    *istate = 1;
    run(other, f, y, yout, tfrom, tout, istate, land, data);
    if(*istate >= 0) {
      switch_to(other);
      ++failovers;
      // a trial that failed outright counts as a failed trial
      if(was_probing || other == 1) {
        cooldown = std::max(cooldown, backoff);
        backoff = std::min(backoff * 2, BACKOFF_MAX);
      }
    } else if(code < 0) {
      *istate = code;
    }
  }
}
