# Compare solvers and features against an lsoda reference.
#
# This is a manual evaluation script, not a unit test (the name does not
# match test-*.R, so it is not picked up by the unit test runner). Run it
# with the package installed:
#
#   Rscript compare-solvers.R
#
# Models (this directory):
# - pk2cmt-ode.cpp:     ODEs; used for lsoda, tsit and vern
# - pk2cmt-expm.cpp:    $LINCMT; solved with the matrix exponential (expm and
#                       expm_full)
# - pk2cmt-pkmodel.cpp: $PKMODEL closed form
#
# All three models have the same compartments (EV, CENT, PERIPH, AUC), the
# same parameters and CL scaled on the WT covariate (WT is 50, 70 and 100 for
# the 3 individuals).
#
# Scenarios cover bolus, infusion, oral absorption, multiple doses, steady
# state, compartment reset and AUC accumulation (including turning the AUC
# compartment off and on).
#
# Reference: the ODE model with lsoda at very tight tolerances. Every other
# configuration is compared to this reference, record by record, and the
# largest difference (scaled by the largest reference value in that column)
# is reported. A configuration passes a scenario when this error is below
# the configuration's tolerance. The lsoda-default configuration (lsoda at the
# model's default tolerances) is a baseline: reported, not scored.

suppressPackageStartupMessages({
  library(mrgsolve)
  library(knitr)
})

options(mrgsolve_mread_quiet = TRUE, width = 200)

# Directory holding this script and the models
script_dir <- function() {
  # source()d
  ofile <- sys.frame(1)$ofile
  if(!is.null(ofile)) return(dirname(normalizePath(ofile)))
  # Rscript
  args <- commandArgs(trailingOnly = FALSE)
  file <- sub("^--file=", "", args[grepl("^--file=", args)])
  if(length(file)) return(dirname(normalizePath(file[1])))
  getwd()
}

dir <- script_dir()
soloc <- file.path(tempdir(), "solver-compare")
dir.create(soloc, showWarnings = FALSE)

load_model <- function(name) {
  mread(name, project = dir, soloc = soloc, quiet = TRUE)
}

models <- list(
  ode = load_model("pk2cmt-ode"),
  expm = load_model("pk2cmt-expm"),
  pkmodel = load_model("pk2cmt-pkmodel")
)

# Individuals: body weight drives CL
wt <- c(50, 70, 100)

# Observation design shared by every scenario and configuration
end <- 96
delta <- 1
add <- c(0.25, 6.5, 13.1, 29.9, 40.05)

# Scenarios that need other observation times (see `designs` after the
# scenarios); every other scenario uses the grid above
add_big <- c(add, 1e3, 1e4)
# tsit and vern need more than maxsteps (20000) for one step of 1e5 time units
# (and for 1e4 when the model is stiff)
add_huge <- c(add, 1e5, 1e6)
explicit <- c("tsit", "vern", "tsit-tight", "vern-tight")

# Scenarios -----------------------------------------------------------------

# One dosing / event record; time-invariant for all individuals
rec <- function(time = 0, amt = 0, cmt = 1, evid = 1, rate = 0, ii = 0,
                addl = 0, ss = 0) {
  data.frame(time = time, amt = amt, cmt = cmt, evid = evid, rate = rate,
             ii = ii, addl = addl, ss = ss)
}

# Add (data column) values for the dosing feature parameters, F1, F2, ALAG1,
# ALAG2, DUR2, RATE2; see the models
with_pars <- function(events, ...) {
  pars <- list(...)
  for(p in names(pars)) events[[p]] <- pars[[p]]
  events
}

scenarios <- list(
  # dose into each compartment, multiple doses
  "bolus-multi"    = rec(amt = 100, cmt = 2, ii = 12, addl = 3),
  "infusion-multi" = rec(amt = 100, cmt = 2, rate = 25, ii = 12, addl = 3),
  "oral-multi"     = rec(amt = 100, cmt = 1, ii = 12, addl = 3),
  "oral-periph"    = rec(amt = 100, cmt = 3, ii = 12, addl = 3),

  # different routes at different times
  "mixed-routes" = rbind(
    rec(time = 0,  amt = 100, cmt = 1),
    rec(time = 6,  amt = 50,  cmt = 2),
    rec(time = 18, amt = 80,  cmt = 2, rate = 10),
    rec(time = 30, amt = 100, cmt = 1, ii = 8, addl = 2)
  ),

  # infusion overlapping an oral dose and an infusion into the same cmt
  "overlap-infusions" = rbind(
    rec(time = 0, amt = 200, cmt = 2, rate = 20),
    rec(time = 4, amt = 100, cmt = 2, rate = 50),
    rec(time = 5, amt = 100, cmt = 1)
  ),

  # steady state
  "ss1-bolus"    = rec(amt = 100, cmt = 2, ii = 12, ss = 1),
  "ss1-oral"     = rec(amt = 100, cmt = 1, ii = 12, ss = 1),
  "ss1-infusion" = rec(amt = 100, cmt = 2, rate = 25, ii = 12, ss = 1),
  # infusion longer than the interval: 400 / 25 = 16 > 12
  "ss1-infusion-long" = rec(amt = 400, cmt = 2, rate = 25, ii = 12, ss = 1),
  "ss1-oral-addl"  = rec(amt = 100, cmt = 1, ii = 12, ss = 1, addl = 3),
  # ss = 2 adds to the existing state
  "ss2-oral" = rbind(
    rec(time = 0, amt = 100, cmt = 1),
    rec(time = 6, amt = 100, cmt = 1, ii = 12, ss = 2)
  ),
  # zero-order steady state: constant infusion (amt = 0, rate > 0, ss = 1)
  "ss1-zero-order" = rec(amt = 0, cmt = 2, rate = 100, ss = 1),
  "ss1-zero-order-oral" = rec(amt = 0, cmt = 1, rate = 100, ss = 1),
  "ss1-zero-order-ii" = rec(amt = 0, cmt = 2, rate = 100, ii = 12, ss = 1),
  # followed by a bolus and an oral dose while the infusion continues
  "ss1-zero-order-then-doses" = rbind(
    rec(time = 0,  amt = 0, cmt = 2, rate = 100, ss = 1),
    rec(time = 10, amt = 100, cmt = 2),
    rec(time = 20, amt = 100, cmt = 1, ii = 12, addl = 2)
  ),
  # zero-order steady state replaces earlier doses
  "ss1-zero-order-after-doses" = rbind(
    rec(time = 0,  amt = 100, cmt = 1, ii = 12, addl = 2),
    rec(time = 30, amt = 0, cmt = 2, rate = 100, ss = 1)
  ),
  "ss1-zero-order-F" = with_pars(
    rec(amt = 0, cmt = 2, rate = 100, ss = 1), F2 = 0.6
  ),
  "ss1-zero-order-reset" = rbind(
    rec(time = 0,  amt = 0, cmt = 2, rate = 100, ss = 1),
    rec(time = 20, evid = 3, cmt = 1),
    rec(time = 30, amt = 100, cmt = 2)
  ),
  "ss1-then-ss1" = rbind(
    rec(time = 0,  amt = 100, cmt = 2, ii = 12, ss = 1),
    rec(time = 24, amt = 200, cmt = 1, ii = 24, ss = 1)
  ),

  # compartment reset
  # evid 3 resets all compartments (including AUC); evid 4 resets and doses
  "reset-evid3" = rbind(
    rec(time = 0,  amt = 100, cmt = 1, ii = 12, addl = 5),
    rec(time = 30, evid = 3, cmt = 1),
    rec(time = 40, amt = 100, cmt = 2)
  ),
  "reset-evid4" = rbind(
    rec(time = 0,  amt = 100, cmt = 1, ii = 12, addl = 5),
    rec(time = 30, amt = 50, cmt = 2, evid = 4),
    rec(time = 50, amt = 100, cmt = 1, rate = 0)
  ),
  "reset-then-ss" = rbind(
    rec(time = 0,  amt = 100, cmt = 1, ii = 12, addl = 2),
    rec(time = 30, amt = 100, cmt = 1, ii = 12, ss = 1, evid = 4)
  ),
  "reset-infusion" = rbind(
    rec(time = 0,  amt = 300, cmt = 2, rate = 20),
    rec(time = 6,  evid = 3, cmt = 1),
    rec(time = 10, amt = 100, cmt = 2, rate = 25, ii = 12, addl = 2)
  ),

  # AUC compartment turned off (evid 2, negative cmt) and on again
  "auc-off-on" = rbind(
    rec(time = 0,  amt = 100, cmt = 1, ii = 12, addl = 5),
    rec(time = 14, evid = 2, cmt = -4),
    rec(time = 40, evid = 2, cmt = 4)
  ),
  # AUC with a steady state dose after the compartment is on
  "auc-ss-bolus" = rbind(
    rec(time = 0,  amt = 100, cmt = 2, ii = 12, ss = 1),
    rec(time = 24, amt = 100, cmt = 2, ii = 12, ss = 1)
  ),
  
  # Modeled F, ALAG, D and R
  # (ss = 2 with a lag time is not supported)
  # bioavailability
  "F-oral-multi" = with_pars(
    rec(amt = 100, cmt = 1, ii = 12, addl = 3), F1 = 0.7
  ),
  "F-bolus-multi" = with_pars(
    rec(amt = 100, cmt = 2, ii = 12, addl = 3), F2 = 0.6
  ),
  # F shortens the infusion: duration = F * amt / rate
  "F-infusion-multi" = with_pars(
    rec(amt = 100, cmt = 2, rate = 25, ii = 12, addl = 3), F2 = 0.6
  ),
  "F-ss-oral" = with_pars(
    rec(amt = 100, cmt = 1, ii = 12, ss = 1), F1 = 0.7
  ),
  "F-ss-infusion" = with_pars(
    rec(amt = 100, cmt = 2, rate = 25, ii = 12, ss = 1), F2 = 1.4
  ),
  
  # lag time
  "ALAG-oral-multi" = with_pars(
    rec(amt = 100, cmt = 1, ii = 12, addl = 3), ALAG1 = 1.5
  ),
  "ALAG-bolus-multi" = with_pars(
    rec(amt = 100, cmt = 2, ii = 12, addl = 3), ALAG2 = 2
  ),
  "ALAG-infusion-multi" = with_pars(
    rec(amt = 100, cmt = 2, rate = 25, ii = 12, addl = 3), ALAG2 = 2
  ),
  "ALAG-ss-oral" = with_pars(
    rec(amt = 100, cmt = 1, ii = 12, ss = 1), ALAG1 = 1.5
  ),
  "ALAG-ss-bolus" = with_pars(
    rec(amt = 100, cmt = 2, ii = 12, ss = 1), ALAG2 = 2
  ),
  "ALAG-ss-infusion" = with_pars(
    rec(amt = 100, cmt = 2, rate = 25, ii = 12, ss = 1), ALAG2 = 2
  ),
  
  # modeled duration (rate = -2) and modeled rate (rate = -1)
  "D-infusion-multi" = with_pars(
    rec(amt = 100, cmt = 2, rate = -2, ii = 12, addl = 3), DUR2 = 4
  ),
  "R-infusion-multi" = with_pars(
    rec(amt = 100, cmt = 2, rate = -1, ii = 12, addl = 3), RATE2 = 25
  ),
  "D-ss-infusion" = with_pars(
    rec(amt = 100, cmt = 2, rate = -2, ii = 12, ss = 1), DUR2 = 4
  ),
  "R-ss-infusion" = with_pars(
    rec(amt = 100, cmt = 2, rate = -1, ii = 12, ss = 1), RATE2 = 25
  ),
  # modeled duration longer than the interval
  "D-ss-infusion-long" = with_pars(
    rec(amt = 400, cmt = 2, rate = -2, ii = 12, ss = 1), DUR2 = 16
  ),
  
  # combinations
  "F-ALAG-D-multi" = with_pars(
    rbind(
      rec(time = 0, amt = 100, cmt = 1, ii = 12, addl = 2),
      rec(time = 6, amt = 100, cmt = 2, rate = -2, ii = 12, addl = 2)
    ), F1 = 0.7, F2 = 0.8, ALAG1 = 1.5, ALAG2 = 1, DUR2 = 3
  ),
  "F-ALAG-R-ss" = with_pars(
    rec(amt = 100, cmt = 2, rate = -1, ii = 12, ss = 1), 
    F2 = 0.8, ALAG2 = 1, RATE2 = 20
  ),
  "F-oral-ss2" = with_pars(
    rbind(
      rec(time = 0, amt = 100, cmt = 1),
      rec(time = 6, amt = 100, cmt = 1, ii = 12, ss = 2)
    ), F1 = 0.7
  ),
  # reset with lagged and modeled doses
  "F-ALAG-reset-evid3" = with_pars(
    rbind(
      rec(time = 0,  amt = 100, cmt = 1, ii = 12, addl = 5),
      rec(time = 30, evid = 3, cmt = 1),
      rec(time = 40, amt = 100, cmt = 2, rate = -2)
    ), F1 = 0.7, F2 = 0.8, ALAG1 = 1.5, ALAG2 = 1, DUR2 = 3
  ),
  "F-ALAG-reset-evid4" = with_pars(
    rbind(
      rec(time = 0,  amt = 100, cmt = 1, ii = 12, addl = 5),
      rec(time = 30, amt = 50, cmt = 2, evid = 4, rate = -1)
    ), F1 = 0.7, F2 = 0.8, ALAG1 = 1.5, ALAG2 = 2, RATE2 = 10
  ),

  # several doses at the same time
  # (records with the same time keep their order in the data)
  # non-steady-state doses into different compartments
  "simul-oral-bolus" = rbind(
    rec(time = 0, amt = 100, cmt = 1, ii = 12, addl = 3),
    rec(time = 0, amt = 50,  cmt = 2, ii = 12, addl = 3)
  ),
  "simul-three-cmt" = rbind(
    rec(time = 0, amt = 100, cmt = 1, ii = 12, addl = 3),
    rec(time = 0, amt = 50,  cmt = 2, ii = 12, addl = 3),
    rec(time = 0, amt = 30,  cmt = 3, ii = 12, addl = 3)
  ),
  "simul-bolus-infusion" = rbind(
    rec(time = 0, amt = 100, cmt = 2, ii = 12, addl = 3),
    rec(time = 0, amt = 100, cmt = 2, rate = 25, ii = 12, addl = 3),
    rec(time = 0, amt = 100, cmt = 1, rate = 20, ii = 12, addl = 3)
  ),
  # steady state and non-steady-state doses mixed at the same time
  "simul-ss1-then-bolus" = rbind(
    rec(time = 0, amt = 100, cmt = 1, ii = 12, ss = 1),
    rec(time = 0, amt = 50,  cmt = 2)
  ),
  # the steady state dose replaces the state, including the earlier bolus
  "simul-bolus-then-ss1" = rbind(
    rec(time = 0, amt = 50,  cmt = 2),
    rec(time = 0, amt = 100, cmt = 1, ii = 12, ss = 1)
  ),
  "simul-ss1-then-infusion" = rbind(
    rec(time = 0, amt = 100, cmt = 1, ii = 12, ss = 1),
    rec(time = 0, amt = 100, cmt = 2, rate = 25, ii = 12, addl = 3)
  ),
  "simul-ss1-ss1" = rbind(
    rec(time = 0, amt = 100, cmt = 1, ii = 12, ss = 1),
    rec(time = 0, amt = 100, cmt = 2, ii = 12, ss = 1)
  ),
  # ss = 2 adds to the state left by the earlier ss = 1 dose
  "simul-ss1-ss2" = rbind(
    rec(time = 0, amt = 100, cmt = 1, ii = 12, ss = 1),
    rec(time = 0, amt = 100, cmt = 2, ii = 12, ss = 2)
  ),
  "simul-ss1-infusion-ss1-oral" = rbind(
    rec(time = 0, amt = 100, cmt = 2, rate = 25, ii = 12, ss = 1),
    rec(time = 0, amt = 100, cmt = 1, ii = 12, ss = 1)
  ),
  # steady state doses at the same time later in the data
  "simul-late-ss1-bolus" = rbind(
    rec(time = 0,  amt = 100, cmt = 1, ii = 12, addl = 2),
    rec(time = 30, amt = 100, cmt = 1, ii = 12, ss = 1, addl = 2),
    rec(time = 30, amt = 50,  cmt = 2, ii = 12, addl = 2)
  ),
  # with modeled F, lag and duration (lag times move the doses apart)
  "simul-F-ALAG-D" = with_pars(
    rbind(
      rec(time = 0, amt = 100, cmt = 1, ii = 12, addl = 3),
      rec(time = 0, amt = 100, cmt = 2, rate = -2, ii = 12, addl = 3)
    ), F1 = 0.7, F2 = 0.8, ALAG1 = 1.5, ALAG2 = 1, DUR2 = 3
  ),
  "simul-F-ALAG-ss" = with_pars(
    rbind(
      rec(time = 0, amt = 100, cmt = 1, ii = 12, ss = 1),
      rec(time = 0, amt = 100, cmt = 2, rate = -2)
    ), F1 = 0.7, F2 = 0.8, ALAG1 = 1.5, ALAG2 = 1, DUR2 = 3
  ),

  # stiff: fast absorption (KA = 500) and fast distribution (Q = 2000, so
  # K23 = 100 and K32 = 200) against slow elimination (K20 = 0.05 / 20);
  # tsit and vern are skipped (see `designs`)
  "stiff-oral-multi" = with_pars(
    rec(amt = 100, cmt = 1, ii = 12, addl = 3), KA = 500, Q = 2000, TVCL = 0.05
  ),
  "stiff-bolus-multi" = with_pars(
    rec(amt = 100, cmt = 2, ii = 12, addl = 3), KA = 500, Q = 2000, TVCL = 0.05
  ),
  "stiff-infusion-multi" = with_pars(
    rec(amt = 100, cmt = 2, rate = 25, ii = 12, addl = 3),
    KA = 500, Q = 2000, TVCL = 0.05
  ),
  "stiff-ss-oral" = with_pars(
    rec(amt = 100, cmt = 1, ii = 12, ss = 1), KA = 500, Q = 2000, TVCL = 0.05
  ),
  "stiff-ss-infusion" = with_pars(
    rec(amt = 100, cmt = 2, rate = 25, ii = 12, ss = 1),
    KA = 500, Q = 2000, TVCL = 0.05
  ),
  "stiff-mixed-routes" = with_pars(
    rbind(
      rec(time = 0,  amt = 100, cmt = 1),
      rec(time = 6,  amt = 50,  cmt = 2),
      rec(time = 18, amt = 80,  cmt = 2, rate = 10),
      rec(time = 30, amt = 100, cmt = 1, ii = 8, addl = 2)
    ), KA = 500, Q = 2000, TVCL = 0.05
  ),

  # large time steps: observations 1e3 and 1e4 time units after the last dose
  # (see `designs`)
  "big-steps-bolus" = rec(amt = 100, cmt = 2, ii = 12, addl = 3),
  "big-steps-oral" = rec(amt = 100, cmt = 1, ii = 12, addl = 3),
  # slow elimination so the state is still nonzero at the late times
  "big-steps-slow" = with_pars(
    rec(amt = 100, cmt = 1, ii = 12, addl = 3), TVCL = 0.001, Q = 0.5
  ),
  # infusion (duration 5000) that ends inside one of the large steps
  "big-steps-infusion-long" = with_pars(
    rec(amt = 1e4, cmt = 2, rate = 2), TVCL = 0.05
  ),
  "big-steps-ss" = rec(amt = 100, cmt = 1, ii = 12, ss = 1),
  # doses far apart: the interval between them is a single large step
  "big-gap-doses" = rbind(
    rec(time = 0,   amt = 100, cmt = 1),
    rec(time = 1e3, amt = 100, cmt = 2),
    rec(time = 1e4, amt = 100, cmt = 1, rate = 20)
  ),
  "big-gap-slow" = with_pars(
    rbind(
      rec(time = 0,   amt = 100, cmt = 1),
      rec(time = 1e3, amt = 100, cmt = 2),
      rec(time = 5e3, amt = 100, cmt = 1, rate = 20)
    ), TVCL = 0.001, Q = 0.5
  ),

  # steps of 1e5 and 1e6 time units; tsit and vern are skipped (maxsteps)
  "huge-steps-bolus" = rec(amt = 100, cmt = 2, ii = 12, addl = 3),
  "huge-steps-slow" = with_pars(
    rec(amt = 100, cmt = 1, ii = 12, addl = 3), TVCL = 0.001, Q = 0.5
  ),
  "huge-steps-infusion-long" = with_pars(
    rec(amt = 1e6, cmt = 2, rate = 2), TVCL = 0.05
  ),
  "huge-steps-stiff" = with_pars(
    rec(amt = 100, cmt = 1, ii = 12, addl = 3), KA = 500, Q = 2000, TVCL = 0.05
  )
)

designs <- list()
for(sc in grep("^big-", names(scenarios), value = TRUE)) {
  designs[[sc]] <- list(end = end, delta = delta, add = add_big)
}
# tsit and vern are not meant for stiff models, so they are skipped
for(sc in grep("^stiff-", names(scenarios), value = TRUE)) {
  designs[[sc]] <- list(end = end, delta = delta, add = add, skip = explicit)
}
for(sc in grep("^huge-", names(scenarios), value = TRUE)) {
  designs[[sc]] <- list(end = end, delta = delta, add = add_huge, skip = explicit)
}
design_for <- function(sc) {
  if(is.null(designs[[sc]])) list(end = end, delta = delta, add = add) else designs[[sc]]
}

# Build the data set: all individuals get the same events and differ by WT
make_data <- function(events) {
  do.call(rbind, lapply(seq_along(wt), function(i) {
    cbind(ID = i, events, WT = wt[i])
  }))
}

# Configurations -------------------------------------------------------------

# tol: largest allowed scaled difference from the reference; NA = baseline,
#   reported but not scored
# rtol/atol: set on the model when not NULL
configs <- list(
  # lsoda-default is a baseline (default tolerances vs the tight reference);
  # it is reported but not scored (tol = NA)
  list(name = "lsoda-default", model = "ode",   solver = "lsoda", tol = NA),
  list(name = "tsit",        model = "ode",     solver = "tsit",  tol = 1e-7),
  list(name = "vern",        model = "ode",     solver = "vern",  tol = 1e-7),
  list(name = "tsit-tight",  model = "ode",     solver = "tsit",  tol = 1e-10,
       rtol = 1e-10, atol = 1e-12),
  list(name = "vern-tight",  model = "ode",     solver = "vern",  tol = 1e-10,
       rtol = 1e-10, atol = 1e-12),
  list(name = "expm",        model = "expm",    solver = "expm",  tol = 5e-10),
  list(name = "expm_full",   model = "expm",    solver = "expm_full", tol = 5e-10),
  list(name = "pkmodel",     model = "pkmodel", solver = NULL,    tol = 1e-10)
)

# Runs expected to do badly ---------------------------------------------------
# The explicit solvers (tsit, vern) are not meant for stiff models. On the
# large-step scenarios the step size is limited by stability, so they stop with
# a stiffness error (or, for some, miss the tolerance). These (scenario, config)
# pairs are known to fail; the script runs them, confirms they still do badly
# and reports them separately. A pair that starts passing is reported as an
# unexpected pass so this list gets updated.
explicit_cfgs <- c("tsit", "vern", "tsit-tight", "vern-tight")
expected_bad <- rbind(
  expand.grid(
    scenario = c("big-steps-bolus", "big-steps-oral", "big-steps-slow",
                 "big-steps-ss", "big-gap-doses", "big-gap-slow"),
    config = explicit_cfgs, stringsAsFactors = FALSE
  ),
  expand.grid(
    scenario = "big-steps-infusion-long",
    config = c("tsit", "vern", "vern-tight"), stringsAsFactors = FALSE
  )
)

reference <- list(model = "ode", solver = "lsoda", rtol = 1e-12, atol = 1e-14)

setup_model <- function(cfg) {
  mod <- models[[cfg$model]]
  if(!is.null(cfg$solver)) mod <- solver(mod, cfg$solver)
  if(!is.null(cfg$rtol)) mod <- update(mod, rtol = cfg$rtol, atol = cfg$atol)
  mod
}

simulate <- function(mod, data, design) {
  as.data.frame(
    mrgsim_d(mod, data, end = design$end, delta = design$delta, add = design$add)
  )
}

# Largest scaled difference across the columns
cols <- c("EV", "CENT", "PERIPH", "AUC", "CP")

compare <- function(x, ref) {
  if(nrow(x) != nrow(ref) || !isTRUE(all.equal(x$time, ref$time)) ||
     !identical(x$ID, ref$ID)) {
    return(list(err = Inf, col = "records"))
  }
  err <- vapply(cols, function(col) {
    max(abs(x[[col]] - ref[[col]])) / max(abs(ref[[col]]), 1e-8)
  }, numeric(1))
  if(anyNA(err)) return(list(err = Inf, col = "NA/NaN"))
  list(err = max(err), col = names(err)[which.max(err)])
}

# Run -----------------------------------------------------------------------

ref_mod <- setup_model(reference)
cfg_mods <- lapply(configs, setup_model)
names(cfg_mods) <- vapply(configs, `[[`, "", "name")

results <- list()

for(sc in names(scenarios)) {
  data <- make_data(scenarios[[sc]])
  design <- design_for(sc)
  ref <- tryCatch(simulate(ref_mod, data, design), error = function(e) e)
  if(inherits(ref, "error")) {
    stop("reference failed for scenario '", sc, "': ", conditionMessage(ref))
  }
  for(cfg in configs) {
    if(cfg$name %in% design$skip) {
      results[[length(results) + 1]] <- data.frame(
        scenario = sc, config = cfg$name, err = NA_real_, col = "skipped",
        tol = NA_real_, stringsAsFactors = FALSE
      )
      next
    }
    out <- tryCatch(simulate(cfg_mods[[cfg$name]], data, design), error = function(e) e)
    if(inherits(out, "error")) {
      msg <- trimws(strsplit(conditionMessage(out), "\n")[[1]][1])
      msg <- sub("^.*selecting a method for function '[^']*': ", "", msg)
      res <- list(err = NA_real_, col = paste("error:", msg))
    } else {
      res <- compare(out, ref)
    }
    results[[length(results) + 1]] <- data.frame(
      scenario = sc, config = cfg$name, err = res$err, col = res$col,
      tol = cfg$tol, stringsAsFactors = FALSE
    )
  }
}

results <- do.call(rbind, results)
results$scored <- !is.na(results$tol)
results$pass <- !results$scored | (!is.na(results$err) & results$err <= results$tol)
results$expected_bad <- paste(results$scenario, results$config) %in%
  paste(expected_bad$scenario, expected_bad$config)
# status: ok, FAIL (unexpected), xfail (expected bad, confirmed), XPASS (expected
# bad but passed)
results$status <- ifelse(results$expected_bad,
                         ifelse(results$pass, "XPASS", "xfail"),
                         ifelse(results$pass, "ok", "FAIL"))
missing_bad <- expected_bad[!paste(expected_bad$scenario, expected_bad$config) %in%
                              paste(results$scenario, results$config), ]

# Report --------------------------------------------------------------------

cat("\nReference: ", reference$model, " model, lsoda, rtol = ", reference$rtol,
    ", atol = ", reference$atol, "\n", sep = "")
cat("Individuals: ", length(wt), " (WT = ", paste(wt, collapse = ", "),
    "); output end = ", end, ", delta = ", delta, "\n\n", sep = "")

cat("Largest scaled difference from the reference ('*' = above tolerance, ",
    "'E' = error)\n\n", sep = "")

fmt <- function(err, pass) {
  ifelse(is.na(err), "E", paste0(formatC(err, format = "e", digits = 1),
                                 ifelse(pass, "", "*")))
}
results$cell <- fmt(results$err, results$pass)
# expected-bad runs are marked [x]
results$cell[results$expected_bad] <- paste0(results$cell[results$expected_bad], "[x]")
results$cell[results$col == "skipped"] <- "-"
wide <- reshape(results[, c("scenario", "config", "cell")],
                idvar = "scenario", timevar = "config", direction = "wide")
names(wide) <- sub("^cell\\.", "", names(wide))
wide <- wide[match(names(scenarios), wide$scenario),
             c("scenario", vapply(configs, `[[`, "", "name"))]
rownames(wide) <- NULL
tols <- vapply(configs, `[[`, 1, "tol")
tol_row <- c("(tolerance)", ifelse(is.na(tols), "baseline", 
                                   formatC(tols, format = "e", digits = 0)))
print(knitr::kable(rbind(wide, tol_row), format = "pipe", row.names = FALSE, align = c("l", rep("r", length(configs)))))

cat("\n'[x]' = expected to do badly (see expected_bad)\n")

show <- function(x) {
  x$err <- format(signif(x$err, 3))
  x$tol <- format(x$tol)
  print(knitr::kable(x[, c("scenario", "config", "err", "tol", "col")],
                     format = "pipe", row.names = FALSE))
}

xfail <- results[results$status == "xfail", ]
cat("\n", nrow(xfail), " of ", nrow(expected_bad), " expected-bad runs confirmed bad",
    if(nrow(xfail)) ":\n\n" else ".\n", sep = "")
if(nrow(xfail)) show(xfail)

xpass <- results[results$status == "XPASS", ]
if(nrow(xpass)) {
  cat("\n", nrow(xpass), " expected-bad runs passed (update expected_bad):\n\n", sep = "")
  show(xpass)
}
if(nrow(missing_bad)) {
  cat("\nexpected_bad entries that did not run (skipped or unknown):\n\n")
  print(knitr::kable(missing_bad, format = "pipe", row.names = FALSE))
}

bad <- results[results$status == "FAIL", ]
cat("\n")
if(nrow(bad)) {
  cat(nrow(bad), "of", sum(results$scored & !results$expected_bad),
      "scored comparisons failed unexpectedly:\n\n")
  show(bad)
} else {
  cat("All ", sum(results$scored & !results$expected_bad),
      " scored comparisons outside expected_bad passed (",
      sum(!results$scored), " baseline comparisons not scored).\n", sep = "")
}

fail <- nrow(bad) + nrow(xpass) + nrow(missing_bad) > 0
if(fail) quit(status = 1, save = "no")

invisible(results)
