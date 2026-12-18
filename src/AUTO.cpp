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

// rodas5p steps are assumed this much larger than tsit5 steps at the same 
// error control (about 1.1 in benchmarks)
const double KAPPA = 1.2;

// Keep rodas5p after a trial only if it needs this much less work
const double MARGIN = 1.5;

// Restarts with the current solver before a change is considered
const long MIN_SPANS = 3;

// Restarts that make up a trial of rodas5p
const long TRIAL_SPANS = 3;

// Steps with the current solver before its step statistics are trusted
const long DWELL = 20;

// Restarts to wait after the first failed trial; doubles each time, capped
const long BACKOFF_START = 10;
const long BACKOFF_MAX = 640;

// tsit5 gives up after this many steps in one call so that a stiff stretch 
// is handed to rodas5p quickly
const int TSIT5_BUDGET = 2000;

} // namespace

AUTO::AUTO(TSIT5* tsit5, RODAS5P* rodas5p, int neq) {
  ts = tsit5;
  ro = rodas5p;
  n = neq;
  cur = 0;
  switches = 0;
  failovers = 0;
  steps_at_switch = 0;
  const double nd = static_cast<double>(n);
  // factorization and stage solves expressed in derivative evaluations; a 
  // call of a small model costs on the order of 60 flops
  la_r = (nd * nd * nd / 3.0 + 9.0 * nd * nd) / 60.0;
  probing = false;
  spans = 0;
  cooldown = 0;
  backoff = BACKOFF_START;
  work_acc[0] = work_acc[1] = 0.0;
  time_acc[0] = time_acc[1] = 0.0;
  t_rate = 0.0;
  ts->Maxsteps = std::min(ts->Maxsteps, TSIT5_BUDGET);
}

void AUTO::reset() {
  ts->reset();
  ro->reset();
}

double AUTO::work(int which) const {
  if(which == 0) return static_cast<double>(ts->nfe);
  return static_cast<double>(ro->nfe) + static_cast<double>(ro->nst) * la_r;
}

void AUTO::switch_to(int which) {
  cur = which;
  spans = 0;
  steps_at_switch = which == 0 ? ts->nst : ro->nst;
  if(which == 0) ts->clear_stats(); else ro->clear_stats();
  work_acc[which] = 0.0;
  time_acc[which] = 0.0;
}

// called once per restart (a dose, a parameter change, ...)
void AUTO::restart_seen() {
  ++spans;
  if(cooldown > 0) --cooldown;
  // let old history fade
  work_acc[cur] *= 0.9;
  time_acc[cur] *= 0.9;
}

void AUTO::consider() {
  
  // A trial of rodas5p: judge it after a few spans
  if(probing) {
    if(spans < TRIAL_SPANS || time_acc[1] <= 0) return;
    const double r_rate = work_acc[1] / time_acc[1];
    probing = false;
    if(r_rate * MARGIN < t_rate) {
      // keep rodas5p
      ++switches;
    } else {
      switch_to(0);
      cooldown = backoff;
      backoff = std::min(backoff * 2, BACKOFF_MAX);
      ++switches;
    }
    return;
  }
  
  if(cur == 0) {
    if(spans < MIN_SPANS || cooldown > 0 || time_acc[0] <= 0) return;
    if(!ts->have_stats() || ts->nst - steps_at_switch < DWELL) return;
    if(ts->stab_ratio() < STIFF_FRACTION * STAB) return;
    // tsit5 is at its stability limit: try rodas5p
    t_rate = work_acc[0] / time_acc[0];
    switch_to(1);
    probing = true;
    ++switches;
    return;
  }
  
  // On rodas5p. Its steps are set by accuracy, so what tsit5 could do at 
  // the same accuracy can be read from them.
  if(spans < MIN_SPANS || !ro->have_stats() || ro->nst - steps_at_switch < DWELL) return;
  if((ro->hacc() / KAPPA) * ro->rho() < STIFF_FRACTION * STAB) {
    switch_to(0);
    cooldown = std::max(cooldown, BACKOFF_START);
    ++switches;
  }
}

void AUTO::run(int which, LSODA_ODE_SYSTEM_TYPE f, std::vector<double>& y,
               double tfrom, double tout, int* istate, bool land, dtype data) {
  const double w0 = work(which);
  if(which == 0) {
    ts->update(f, y, tfrom, tout, istate, land, data);
  } else {
    ro->update(f, y, tfrom, tout, istate, land, data);
  }
  if(*istate >= 0) {
    work_acc[which] += work(which) - w0;
    time_acc[which] += tout - tfrom;
  }
}

void AUTO::update(LSODA_ODE_SYSTEM_TYPE f, std::vector<double>& y, 
                  double tfrom, double tout, int* istate, bool land, 
                  dtype data) {
  
  if(n < 1 || tfrom == tout) return;
  
  if(*istate == 1) restart_seen();
  
  const int before = cur;
  consider();
  if(cur != before) *istate = 1; // new solver starts from y
  
  run(cur, f, y, tfrom, tout, istate, land, data);
  
  if(*istate < 0) {
    // The other solver gets a turn from the same state; y is unchanged by 
    // a failed call
    const int other = 1 - cur;
    *istate = 1;
    probing = false;
    run(other, f, y, tfrom, tout, istate, land, data);
    if(*istate >= 0) {
      switch_to(other);
      ++failovers;
      if(other == 0) cooldown = std::max(cooldown, BACKOFF_START);
    }
  }
}
