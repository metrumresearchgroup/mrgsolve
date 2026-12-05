# Copyright (C) 2013 - 2026  Metrum Research Group
#
# This file is part of mrgsolve.
#
# mrgsolve is free software: you can redistribute it and/or modify it
# under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 2 of the License, or
# (at your option) any later version.
#
# mrgsolve is distributed in the hope that it will be useful, but
# WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with mrgsolve.  If not, see <http://www.gnu.org/licenses/>.

# Simulation scenarios that exercise the DEVTRAN loop: bolus, infusion,
# steady state, and reset (EVID 4) with obsaug, each crossed with recsort 1-4.
# Used by test-devtran-equivalence.R and by
# inst/maintenance/devtran-reference.R, which writes the stored reference
# output. Doses fall on output times so that recsort makes a difference.

devtran_scenario_code <- '
$PARAM CL = 1.1, V = 20, KA = 1.3, LAG = 0, MT = 5.5
$CMT GUT CENT
$GLOBAL
double KAi = 0;
$MAIN
ALAG_GUT = LAG;
KAi = KA;
double mt = self.mtime(MT);
if(TIME >= mt) KAi = KA / 2;
$ODE
dxdt_GUT = -KAi * GUT;
dxdt_CENT = KAi * GUT - (CL / V) * CENT;
$TABLE
capture CP = CENT / V;
$CAPTURE KAi
'

devtran_scenario_model <- function() {
  mcode("devtran-scenarios", devtran_scenario_code, quiet = TRUE)
}

devtran_scenarios <- function() {
  doses <- list(
    bolus = list(
      events = ev(amt = 100, cmt = 1, ii = 12, addl = 3),
      param = list(LAG = 0.7)
    ),
    infusion = list(
      events = ev(amt = 100, cmt = 2, rate = 50, ii = 12, addl = 3)
    ),
    ss = list(
      events = ev(amt = 100, cmt = 1, ii = 12, addl = 2, ss = 1, time = 6),
      param = list(LAG = 0.7)
    ),
    reset = list(
      data = data.frame(
        ID = c(1, 1, 2, 2),
        time = c(0, 30, 0, 30),
        evid = c(1, 4, 1, 4),
        cmt = 1,
        amt = c(100, 50, 200, 100),
        rate = c(0, 0, 0, 25),
        ii = c(12, 0, 12, 0),
        addl = c(1, 0, 1, 0)
      ),
      obsaug = TRUE
    )
  )
  ans <- list()
  for(d in names(doses)) {
    for(r in 1:4) {
      ans[[paste0(d, "-recsort", r)]] <- c(doses[[d]], list(recsort = r))
    }
  }
  ans
}

devtran_scenario_run <- function(mod, sc) {
  if(!is.null(sc$param)) mod <- param(mod, sc$param)
  args <- list(
    mod,
    recsort = sc$recsort,
    tad = TRUE,
    end = 48,
    delta = 0.5,
    carry_out = "evid,amt"
  )
  if(!is.null(sc$events)) args$events <- sc$events
  if(!is.null(sc$data)) args$data <- sc$data
  if(isTRUE(sc$obsaug)) args$obsaug <- TRUE
  out <- do.call(mrgsim, args)
  as.matrix(as.data.frame(out))
}
