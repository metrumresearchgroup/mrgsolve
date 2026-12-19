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

# Tests for the explicit Runge-Kutta solvers (tsit5 and vern7). In each test,
# the model is simulated with the default solver (lsoda), then again with
# solver = "tsit5" and solver = "vern7", with the same expectations for each.
#
# Approach:
# - Accuracy: check against a closed form (PKMODEL) solution and check that
#   error shrinks as the tolerance is tightened.
# - Agreement with lsoda: lsoda is the reference. Simulate the house model
#   with each dosing scenario (bolus, infusion, reset, steady state, ...) at
#   every recsort and require the same records and nearly the same values.
# - Integration with the simulation loop: multiple ids / idata, time-varying
#   covariates, custom tolerances and hmax, $GLOBAL values set in $ODE, and
#   solver is ignored for closed form models.
# - Failure handling: step limit and non-finite derivatives report an error.
# - vern7 only: output inside a step (dense output) agrees with output when
#   steps are landed on the output times.

library(testthat)
library(mrgsolve)
library(dplyr)

Sys.setenv(R_TESTS="")
options("mrgsolve_mread_quiet"=TRUE)

# Largest difference scaled by the largest value in the column
max_rel_diff <- function(x, y, cols) {
  x <- as.data.frame(x)
  y <- as.data.frame(y)
  max(vapply(cols, function(col) {
    max(abs(x[[col]] - y[[col]])) / max(abs(y[[col]]), 1e-8)
  }, numeric(1)))
}

# One compartment model with first-order absorption; as ODEs and closed form
mod_ode <- modlib("pk1cmt")
mod_pk <- modlib("pk1")

# Indirect response model with a two-compartment PK model
mod_pkpd <- modlib("irm1")

cols_pkpd <- c("EV", "CENT", "PERIPH", "RESP")

test_that("solver slot defaults to lsoda and can be updated", {
  expect_identical(mod_pkpd@solver, "lsoda")
  expect_match(capture.output(show(mod_pkpd)), "^  lsoda:", all = FALSE)
  expect_error(update(mod_pkpd, solver = "foo"), "solver must be")
  
  mod <- update(mod_pkpd, solver = "tsit5")
  expect_identical(mod@solver, "tsit5")
  expect_error(update(mod_pkpd, solver = c("lsoda", "tsit5")), "solver must be")
  expect_match(capture.output(show(mod)), "^  tsit5:", all = FALSE)
  
  mod <- update(mod_pkpd, solver = "vern7")
  expect_identical(mod@solver, "vern7")
  expect_error(update(mod_pkpd, solver = c("lsoda", "vern7")), "solver must be")
  expect_match(capture.output(show(mod)), "^  vern7:", all = FALSE)
})

test_that("solvers match the closed form solution", {
  ode <- update(mod_ode, end = 96, delta = 0.1, rtol = 1e-10, atol = 1e-10)
  pk <- update(mod_pk, end = 96, delta = 0.1)
  e <- ev(amt = 100, ii = 12, addl = 6)
  ref <- mrgsim_df(pk, events = e)
  
  out <- mrgsim_df(ode, events = e, solver = "tsit5")
  expect_lt(max_rel_diff(out, ref, c("EV", "CENT")), 1e-8)
  
  out <- mrgsim_df(ode, events = e, solver = "vern7")
  expect_lt(max_rel_diff(out, ref, c("EV", "CENT")), 1e-8)
})

# Largest error against the reference at a tolerance
rel_err <- function(tol, ref, e, solver) {
  mod <- update(mod_pkpd, end = 96, delta = 0.1, rtol = tol, atol = tol)
  out <- mrgsim_df(mod, events = e, solver = solver)
  max_rel_diff(out, ref, cols_pkpd)
}

test_that("error decreases at about the tolerance", {
  e <- ev(amt = 100, ii = 12, addl = 6)
  mod <- update(mod_pkpd, end = 96, delta = 0.1, rtol = 1e-12, atol = 1e-12)
  ref <- mrgsim_df(mod, events = e)
  tols <- c(1e-4, 1e-6, 1e-8)
  
  err <- vapply(tols, rel_err, numeric(1), ref = ref, e = e, solver = "tsit5")
  expect_true(all(diff(err) < 0))
  expect_lt(err[1], 1e-3)
  expect_lt(err[3], 1e-6)
  
  err <- vapply(tols, rel_err, numeric(1), ref = ref, e = e, solver = "vern7")
  expect_true(all(diff(err) < 0))
  expect_lt(err[1], 1e-3)
  expect_lt(err[3], 1e-6)
})

# Compare tsit5 and vern7 to lsoda on the house model for one dosing scenario 
# at each recsort
expect_matches_lsoda <- function(..., obsaug = FALSE) {
  mod <- update(zero_re(house()), rtol = 1e-9, atol = 1e-9)
  cols <- c("GUT", "CENT", "RESP")
  for(recsort in 1:4) {
    args <- list(..., recsort = recsort, obsaug = obsaug, end = 48, delta = 0.5)
    info <- paste("recsort", recsort)
    a <- do.call(mrgsim_df, c(list(mod), args))
    
    b <- do.call(mrgsim_df, c(list(mod, solver = "tsit5"), args))
    expect_identical(dim(a), dim(b), info = info)
    expect_identical(a$time, b$time, info = info)
    expect_lt(max_rel_diff(b, a, cols), 1e-6)
    
    b <- do.call(mrgsim_df, c(list(mod, solver = "vern7"), args))
    expect_identical(dim(a), dim(b), info = info)
    expect_identical(a$time, b$time, info = info)
    expect_lt(max_rel_diff(b, a, cols), 1e-6)
  }
}

test_that("solvers agree with lsoda: bolus", {
  expect_matches_lsoda(events = ev(amt = 100, cmt = 1, ii = 12, addl = 3))
})

test_that("solvers agree with lsoda: infusion", {
  expect_matches_lsoda(
    events = ev(amt = 100, cmt = 2, rate = 50, ii = 12, addl = 3)
  )
})

test_that("solvers agree with lsoda: reset", {
  data <- data.frame(
    ID = c(1, 1, 2, 2), 
    time = c(0, 30, 0, 30), 
    evid = c(1, 3, 1, 3),
    cmt = 1, 
    amt = c(100, 0, 200, 0), 
    ii = c(12, 0, 12, 0), 
    addl = c(1, 0, 1, 0)
  )
  expect_matches_lsoda(data = data, obsaug = TRUE)
})

test_that("solvers agree with lsoda: reset and dose", {
  data <- data.frame(
    ID = c(1, 1, 2, 2), 
    time = c(0, 30, 0, 30), 
    evid = c(1, 4, 1, 4),
    cmt = 1, 
    amt = c(100, 50, 200, 100), 
    rate = c(0, 0, 0, 25),
    ii = c(12, 0, 12, 0), 
    addl = c(1, 0, 1, 0)
  )
  expect_matches_lsoda(data = data, obsaug = TRUE)
})

test_that("solvers agree with lsoda: steady state", {
  expect_matches_lsoda(
    events = ev(amt = 100, cmt = 1, ii = 12, addl = 2, ss = 1, time = 6)
  )
})

test_that("solvers handle many ids, idata and tiny intervals", {
  idata <- expand.idata(CL = seq(0.5, 3, length.out = 6))
  
  e <- ev(amt = 100, ii = 12, addl = 5)
  
  mod <- update(mod_pkpd, end = 72, delta = 0.25, rtol = 1e-9, atol = 1e-9)
  
  a <- mrgsim_df(mod, events = e, idata = idata)
  
  b <- mrgsim_df(mod, events = e, idata = idata, solver = "tsit5")
  expect_identical(a$ID, b$ID)
  expect_lt(max_rel_diff(b, a, cols_pkpd), 1e-6)
  
  # No state leaks from one individual to the next
  one <- mrgsim_df(mod, events = e, idata = idata[4, ], solver = "tsit5")
  expect_equal(one$CENT, b$CENT[b$ID == 4])
  
  b <- mrgsim_df(mod, events = e, idata = idata, solver = "vern7")
  expect_identical(a$ID, b$ID)
  expect_lt(max_rel_diff(b, a, cols_pkpd), 1e-6)
  one <- mrgsim_df(mod, events = e, idata = idata[4, ], solver = "vern7")
  expect_equal(one$CENT, b$CENT[b$ID == 4])
})

test_that("solvers follow time-varying covariates", {
  # WT affects CL and VC in the house model
  mod <- update(zero_re(house()), rtol = 1e-9, atol = 1e-9)
  data <- data.frame(
    ID = 1, 
    time = c(0, 0, 3, 7, 11, 20, 30), 
    evid = c(1, 0, 0, 0, 0, 1, 0), 
    amt = c(100, 0, 0, 0, 0, 100, 0),
    cmt = 1, 
    WT = c(70, 70, 55, 55, 90, 90, 40)
  )
  for(nocb in c(TRUE, FALSE)) {
    sim <- function(...) {
      mrgsim_df(mod, data, obsaug = TRUE, nocb = nocb, end = -1, ...)
    }
    a <- sim()
    
    b <- sim(solver = "tsit5")
    expect_equal(a$time, b$time)
    expect_lt(max_rel_diff(b, a, c("GUT", "CENT", "RESP")), 1e-6)
    
    b <- sim(solver = "vern7")
    expect_equal(a$time, b$time)
    expect_lt(max_rel_diff(b, a, c("GUT", "CENT", "RESP")), 1e-6)
  }
})

test_that("solvers work with custom tolerances and hmax", {
  e <- ev(amt = 100)
  
  scalar <- update(mod_pkpd, rtol = 1e-8, atol = 1e-8)
  
  a <- mrgsim_df(scalar, events = e)
  
  mod <- custom_rtol(mod_pkpd, .default = 1e-8)
  mod <- custom_atol(mod, .default = 1e-8)
  
  expect_equal(mod@itol, 4)
  expect_true(all(mod@vec_rtol == 1e-8))
  expect_true(all(mod@vec_atol == 1e-8))
  
  b <- mrgsim_df(mod, events = e, solver = "tsit5")
  expect_lt(max_rel_diff(b, a, cols_pkpd), 1e-6)
  
  b <- mrgsim_df(mod, events = e, solver = "tsit5", hmax = 0.1)
  expect_lt(max_rel_diff(b, a, cols_pkpd), 1e-6)
  
  b <- mrgsim_df(mod, events = e, solver = "vern7")
  expect_lt(max_rel_diff(b, a, cols_pkpd), 1e-6)
  
  b <- mrgsim_df(mod, events = e, solver = "vern7", hmax = 0.1)
  expect_lt(max_rel_diff(b, a, cols_pkpd), 1e-6)
})

test_that("solvers report failures", {
  # The solver writes its report to stderr and then errors
  quiet_try <- function(expr) {
    msg <- capture.output(res <- try(expr, silent = TRUE), type = "message")
    list(result = res, message = paste(msg, collapse = "\n"))
  }
  stiff <- mcode("rk-stiff", '
  $PARAM K = 1e6
  $CMT A B
  $ODE
  dxdt_A = -K * (A - B);
  dxdt_B = 1 - B;
  ', quiet = TRUE)
  bad <- mcode("rk-nan", '
  $CMT A
  $ODE
  dxdt_A = log(-1.0 * (1 + A));
  ', quiet = TRUE)
  
  # The stiff model is fine with lsoda
  mod <- update(stiff, maxsteps = 5000)
  out <- mrgsim(mod, init = list(A = 1), end = 10)
  expect_true(all(is.finite(out$A)))
  
  x <- quiet_try(
    mrgsim(stiff, init = list(A = 1), end = 10, solver = "tsit5", maxsteps = 100)
  )
  expect_s3_class(x$result, "try-error")
  expect_match(as.character(x$result), "simulation terminated")
  expect_match(x$message, "tsit5 returned with negative istate: -1")
  expect_match(x$message, "solver = \"lsoda\"", fixed = TRUE)
  
  x <- quiet_try(mrgsim(bad, init = list(A = 1), solver = "tsit5"))
  expect_s3_class(x$result, "try-error")
  expect_match(x$message, "non-finite")
  
  x <- quiet_try(
    mrgsim(stiff, init = list(A = 1), end = 10, solver = "vern7", maxsteps = 100)
  )
  expect_s3_class(x$result, "try-error")
  expect_match(as.character(x$result), "simulation terminated")
  expect_match(x$message, "vern7 returned with negative istate: -1")
  expect_match(x$message, "solver = \"lsoda\"", fixed = TRUE)
  
  x <- quiet_try(mrgsim(bad, init = list(A = 1), solver = "vern7"))
  expect_s3_class(x$result, "try-error")
  expect_match(x$message, "non-finite")
})

test_that("solver is ignored when the model uses a closed form solution", {
  e <- ev(amt = 100, ii = 12, addl = 3)
  a <- mrgsim_df(mod_pk, events = e)
  expect_identical(a, mrgsim_df(mod_pk, events = e, solver = "tsit5"))
  expect_identical(a, mrgsim_df(mod_pk, events = e, solver = "vern7"))
})

test_that("values computed in $ODE reflect the state at each record", {
  # init_derivs() runs the model after every advance so that $GLOBAL values 
  # set in $ODE are current in $TABLE; tsit5 reuses its last stage for this 
  # when a step lands on the record time and calls the model otherwise
  mod <- mcode("rk-global", '
  $PARAM CL = 1.1, V = 20, KA = 1.3
  $CMT GUT CENT
  $GLOBAL
  double cpg = 0;
  $ODE
  cpg = CENT / V;
  dxdt_GUT = -KA * GUT;
  dxdt_CENT = KA * GUT - (CL / V) * CENT;
  $TABLE
  capture CPG = cpg;
  capture CPT = CENT / V;
  ', quiet = TRUE)
  e <- ev(amt = 100, ii = 12, addl = 3)
  
  out <- mrgsim_df(mod, events = e, end = 48, delta = 0.5)
  expect_equal(out$CPG, out$CPT)
  out <- mrgsim_df(mod, events = e, end = 48, delta = 0.5, solver = "tsit5")
  expect_equal(out$CPG, out$CPT)
  out <- mrgsim_df(mod, events = e, end = 48, delta = 0.5, solver = "vern7")
  expect_equal(out$CPG, out$CPT)
})

test_that("vern7 gives the same answer whatever output times are asked for", {
  # Output inside a step comes from the dense output; output at other times
  # lands steps on them; both should agree at the shared times
  e <- ev(amt = 100, ii = 12, addl = 13)
  mod <- update(mod_pkpd, solver = "vern7", rtol = 1e-9, atol = 1e-9)
  a <- mrgsim_df(mod, events = e, end = 168, delta = 1)
  b <- mrgsim_df(mod, events = e, end = 168, delta = 0.25)
  b <- b[b$time %in% a$time, ]
  expect_identical(nrow(a), nrow(b))
  expect_lt(max_rel_diff(b, a, cols_pkpd), 1e-7)
})

test_that("verbose reports steps for tsit5 and vern7, not lsoda", {
  e <- ev(amt = 100, ii = 12, addl = 3)
  mod <- update(mod_pkpd, verbose = TRUE)
  
  txt <- capture.output(mrgsim(mod, events = e, end = 48))
  expect_false(any(grepl("accepted steps", txt)))
  
  txt <- capture.output(mrgsim(mod, events = e, end = 48, solver = "tsit5"))
  expect_match(txt, "solver = tsit5; accepted steps: [0-9]+", all = FALSE)
  
  txt <- capture.output(mrgsim(mod, events = e, end = 48, solver = "vern7"))
  expect_match(txt, "solver = vern7; accepted steps: [0-9]+", all = FALSE)
})
