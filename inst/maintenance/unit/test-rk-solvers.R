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

# Tests for the explicit Runge-Kutta solvers (tsit and vern). In each test,
# the model is simulated with the default solver (lsoda), then again with
# solver = "tsit" and solver = "vern", with the same expectations for each.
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
# - vern only: output inside a step (dense output) agrees with output when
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
  expect_identical(mod_pkpd@advan, 13)
  expect_match(capture.output(show(mod_pkpd)), "^  lsoda:", all = FALSE)
  expect_match(capture.output(show(mod_pk)), "^  closed form:", all = FALSE)
  expect_false(any(grepl("lsoda", capture.output(show(mod_pk)))))
  expect_error(update(mod_pkpd, solver = "foo"), "solver must be")
  
  mod <- update(mod_pkpd, solver = "tsit")
  expect_identical(mod@advan, 54)
  expect_error(update(mod_pkpd, solver = c("lsoda", "tsit")), "solver must be")
  expect_match(capture.output(show(mod)), "^  tsit:", all = FALSE)
  
  mod <- update(mod_pkpd, solver = "vern")
  expect_identical(mod@advan, 76)
  expect_error(update(mod_pkpd, solver = c("lsoda", "vern")), "solver must be")
  expect_match(capture.output(show(mod)), "^  vern:", all = FALSE)
})

test_that("solver() gets and sets the solver", {
  expect_identical(solver(mod_pkpd), "lsoda")
  
  mod <- solver(mod_pkpd, "tsit")
  expect_identical(solver(mod), "tsit")
  expect_identical(mod@advan, 54)
  
  mod <- solver(mod, "vern", rtol = 1e-8, atol = 1e-10)
  expect_identical(solver(mod), "vern")
  expect_equal(mod@rtol, 1e-8)
  expect_equal(mod@atol, 1e-10)
  
  expect_error(solver(mod_pkpd, "foo"), "solver must be")
  expect_error(solver(mod_pkpd, rtol = 1e-8), "name")
  expect_error(solver(1), "model object")
})

test_that("solver() on a closed-form model", {
  expect_identical(solver(mod_pk), NA_character_)
  expect_error(solver(mod_pk, "tsit"), "not solved with ODEs")
})

test_that("solvers match the closed form solution", {
  ode <- update(mod_ode, end = 96, delta = 0.1, rtol = 1e-10, atol = 1e-10)
  pk <- update(mod_pk, end = 96, delta = 0.1)
  e <- ev(amt = 100, ii = 12, addl = 6)
  ref <- mrgsim_df(pk, events = e)
  
  out <- mrgsim_df(ode, events = e, solver = "tsit")
  expect_lt(max_rel_diff(out, ref, c("EV", "CENT")), 1e-8)
  
  out <- mrgsim_df(ode, events = e, solver = "vern")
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
  
  err <- vapply(tols, rel_err, numeric(1), ref = ref, e = e, solver = "tsit")
  expect_true(all(diff(err) < 0))
  expect_lt(err[1], 1e-3)
  expect_lt(err[3], 1e-6)
  
  err <- vapply(tols, rel_err, numeric(1), ref = ref, e = e, solver = "vern")
  expect_true(all(diff(err) < 0))
  expect_lt(err[1], 1e-3)
  expect_lt(err[3], 1e-6)
})

# Compare tsit and vern to lsoda on the house model for one dosing scenario 
# at each recsort
expect_matches_lsoda <- function(..., obsaug = FALSE) {
  mod <- update(zero_re(house()), rtol = 1e-9, atol = 1e-9)
  cols <- c("GUT", "CENT", "RESP")
  for(recsort in 1:4) {
    args <- list(..., recsort = recsort, obsaug = obsaug, end = 48, delta = 0.5)
    info <- paste("recsort", recsort)
    a <- do.call(mrgsim_df, c(list(mod), args))
    
    b <- do.call(mrgsim_df, c(list(mod, solver = "tsit"), args))
    expect_identical(dim(a), dim(b), info = info)
    expect_identical(a$time, b$time, info = info)
    expect_lt(max_rel_diff(b, a, cols), 1e-6)
    
    b <- do.call(mrgsim_df, c(list(mod, solver = "vern"), args))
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
  
  b <- mrgsim_df(mod, events = e, idata = idata, solver = "tsit")
  expect_identical(a$ID, b$ID)
  expect_lt(max_rel_diff(b, a, cols_pkpd), 1e-6)
  
  # No state leaks from one individual to the next
  one <- mrgsim_df(mod, events = e, idata = idata[4, ], solver = "tsit")
  expect_equal(one$CENT, b$CENT[b$ID == 4])
  
  b <- mrgsim_df(mod, events = e, idata = idata, solver = "vern")
  expect_identical(a$ID, b$ID)
  expect_lt(max_rel_diff(b, a, cols_pkpd), 1e-6)
  one <- mrgsim_df(mod, events = e, idata = idata[4, ], solver = "vern")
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
    
    b <- sim(solver = "tsit")
    expect_equal(a$time, b$time)
    expect_lt(max_rel_diff(b, a, c("GUT", "CENT", "RESP")), 1e-6)
    
    b <- sim(solver = "vern")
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
  
  b <- mrgsim_df(mod, events = e, solver = "tsit")
  expect_lt(max_rel_diff(b, a, cols_pkpd), 1e-6)
  
  b <- mrgsim_df(mod, events = e, solver = "tsit", hmax = 0.1)
  expect_lt(max_rel_diff(b, a, cols_pkpd), 1e-6)
  
  b <- mrgsim_df(mod, events = e, solver = "vern")
  expect_lt(max_rel_diff(b, a, cols_pkpd), 1e-6)
  
  b <- mrgsim_df(mod, events = e, solver = "vern", hmax = 0.1)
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
    mrgsim(stiff, init = list(A = 1), end = 10, solver = "tsit", maxsteps = 100)
  )
  expect_s3_class(x$result, "try-error")
  expect_match(as.character(x$result), "simulation terminated")
  expect_match(x$message, "tsit returned with negative istate: -1")
  expect_match(x$message, "solver = \"lsoda\"", fixed = TRUE)
  
  x <- quiet_try(mrgsim(bad, init = list(A = 1), solver = "tsit"))
  expect_s3_class(x$result, "try-error")
  expect_match(x$message, "non-finite")
  
  x <- quiet_try(
    mrgsim(stiff, init = list(A = 1), end = 10, solver = "vern", maxsteps = 100)
  )
  expect_s3_class(x$result, "try-error")
  expect_match(as.character(x$result), "simulation terminated")
  expect_match(x$message, "vern returned with negative istate: -1")
  expect_match(x$message, "solver = \"lsoda\"", fixed = TRUE)
  
  x <- quiet_try(mrgsim(bad, init = list(A = 1), solver = "vern"))
  expect_s3_class(x$result, "try-error")
  expect_match(x$message, "non-finite")
})

test_that("solver is ignored when the model uses a closed form solution", {
  e <- ev(amt = 100, ii = 12, addl = 3)
  a <- mrgsim_df(mod_pk, events = e)
  expect_identical(a, mrgsim_df(mod_pk, events = e, solver = "tsit"))
  expect_identical(a, mrgsim_df(mod_pk, events = e, solver = "vern"))
})

test_that("values computed in $ODE reflect the state at each record", {
  # init_derivs() runs the model after every advance so that $GLOBAL values 
  # set in $ODE are current in $TABLE; tsit reuses its last stage for this 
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
  out <- mrgsim_df(mod, events = e, end = 48, delta = 0.5, solver = "tsit")
  expect_equal(out$CPG, out$CPT)
  out <- mrgsim_df(mod, events = e, end = 48, delta = 0.5, solver = "vern")
  expect_equal(out$CPG, out$CPT)
})

test_that("$ODE values are current when an interior record precedes an endpoint", {
  # hmax forces several steps per record so that an interior record is
  # interpolated from a step that a later exact-endpoint record reuses
  mod <- mcode("rk-global-interior", '
  $PARAM K = 0.1, V = 10
  $CMT CENT
  $ODE
  double CP = CENT / V;
  dxdt_CENT = -K * CENT;
  $TABLE
  capture CHECK = CENT / V;
  $CAPTURE CP
  ', quiet = TRUE)
  for(solver in c("tsit", "vern")) {
    out <- mrgsim_df(
      mod,
      ev(amt = 100),
      solver = solver,
      end = 0.4,
      delta = 0.05,
      hmax = 0.1,
      rtol = 1e-4
    )
    out <- out[out$time > 0, ]
    expect_equal(out$CP, out$CHECK)
  }
})

test_that("output times near a large time origin are interpolated", {
  # Within 1e-12 * t of the step end at t = 2^30 spans more than a step
  mod <- mcode("rk-clock", '
  $INIT X = 1
  $ODE
  dxdt_X = 1024;
  ', quiet = TRUE)
  for(solver in c("tsit", "vern")) {
    for(origin in c(0, 2^30)) {
      d <- data.frame(ID = 1, time = origin + (0:4) / 2048)
      out <- mrgsim_df(
        mod,
        data = d,
        solver = solver,
        hmax = 1 / 1024,
        rtol = 1e-6,
        atol = 1e-8
      )
      expect_equal(out$X, 1 + 1024 * (d$time - origin), tolerance = 1e-6)
    }
  }
})

test_that("a valid hmin is tried before the step is declared too small", {
  # Zero initial amount gives a tiny first trial step, below hmin
  mod <- mcode("rk-hmin", '
  $INIT X = 0
  $ODE
  dxdt_X = 1024;
  ', quiet = TRUE)
  for(solver in c("lsoda", "tsit", "vern")) {
    out <- mrgsim_df(mod, solver = solver, hmin = 0.001, end = 1, delta = 1)
    expect_equal(out$X, c(0, 1024))
  }
  
  # Still an error when even the minimum step does not meet the tolerance
  stiff <- mcode("rk-hmin-stiff", '
  $PARAM K = 1e6
  $CMT A B
  $ODE
  dxdt_A = -K * (A - B);
  dxdt_B = 1 - B;
  ', quiet = TRUE)
  for(solver in c("tsit", "vern")) {
    capture.output(
      x <- try(mrgsim(stiff, init = list(A = 1), end = 10, solver = solver, 
                      hmin = 0.1), silent = TRUE), 
      type = "message"
    )
    expect_s3_class(x, "try-error")
  }
})

test_that("negative tolerances and step bounds are rejected", {
  mod <- mcode("rk-neg", '
  $INIT X = 1
  $ODE
  dxdt_X = -X;
  ', quiet = TRUE)
  for(solver in c("tsit", "vern")) {
    m <- update(mod, solver = solver)
    expect_error(mrgsim(update(m, rtol = -1)), "rtol must be non-negative")
    expect_error(mrgsim(update(m, atol = -1)), "atol must be non-negative")
    expect_error(mrgsim(update(m, hmin = -1)), "hmin must be non-negative")
    expect_error(mrgsim(update(m, hmax = -1)), "hmax must be non-negative")
    expect_error(mrgsim(update(m, hmin = 0.1, hmax = 0.01)),
                 "hmin must not exceed hmax")
    expect_s4_class(mrgsim(update(m, hmin = 0.1, hmax = 0)), "mrgsims")
    # zero is meaningful for the step bounds and for either tolerance alone
    expect_s4_class(mrgsim(update(m, hmin = 0, hmax = 0)), "mrgsims")
    expect_s4_class(mrgsim(update(m, rtol = 0, atol = 1e-8)), "mrgsims")
    expect_s4_class(mrgsim(update(m, rtol = 1e-8, atol = 0)), "mrgsims")
  }
})

test_that("vern gives the same answer whatever output times are asked for", {
  # Output inside a step comes from the dense output; output at other times
  # lands steps on them; both should agree at the shared times
  e <- ev(amt = 100, ii = 12, addl = 13)
  mod <- update(mod_pkpd, solver = "vern", rtol = 1e-9, atol = 1e-9)
  a <- mrgsim_df(mod, events = e, end = 168, delta = 1)
  b <- mrgsim_df(mod, events = e, end = 168, delta = 0.25)
  b <- b[b$time %in% a$time, ]
  expect_identical(nrow(a), nrow(b))
  expect_lt(max_rel_diff(b, a, cols_pkpd), 1e-7)
})

test_that("verbose reports steps for tsit and vern, not lsoda", {
  e <- ev(amt = 100, ii = 12, addl = 3)
  mod <- update(mod_pkpd, verbose = TRUE)
  
  txt <- capture.output(mrgsim(mod, events = e, end = 48))
  expect_false(any(grepl("accepted steps", txt)))
  
  txt <- capture.output(mrgsim(mod, events = e, end = 48, solver = "tsit"))
  expect_match(txt, "solver = tsit; accepted steps: [0-9]+", all = FALSE)
  
  txt <- capture.output(mrgsim(mod, events = e, end = 48, solver = "vern"))
  expect_match(txt, "solver = vern; accepted steps: [0-9]+", all = FALSE)
})

test_that("tsit and vern stop when the model is stiff", {
  quiet_try <- function(expr) {
    msg <- capture.output(res <- try(expr, silent = TRUE), type = "message")
    list(result = res, message = paste(msg, collapse = "\n"))
  }
  stiff <- mcode("rk-stiffsteps", '
  $PARAM K = 1e4
  $CMT A B
  $ODE
  dxdt_A = -K * A;
  dxdt_B = -0.1 * B;
  ', quiet = TRUE)
  stiff <- update(stiff, init = list(A = 100, B = 100))
  expect_equal(stiff@stiffsteps, 100)
  expect_equal(as.list(stiff)$stiffsteps, 100)
  for(solver in c("tsit", "vern")) {
    x <- quiet_try(mrgsim(stiff, end = 10, solver = solver))
    expect_s3_class(x$result, "try-error")
    expect_match(x$message, paste0(solver, " returned with negative istate: -11"))
    expect_match(x$message, "stiff")
    expect_match(x$message, "solver = \"lsoda\"", fixed = TRUE)
    
    # Turned off: the solver finishes and agrees with lsoda
    out <- mrgsim_df(stiff, end = 10, solver = solver, stiffsteps = 0)
    ref <- mrgsim_df(stiff, end = 10, solver = "lsoda")
    expect_equal(out$B, ref$B, tolerance = 1e-5)
    
    # More steps are allowed than the solver takes
    out <- mrgsim_df(stiff, end = 10, solver = solver, stiffsteps = 1e6)
    expect_equal(out$B, ref$B, tolerance = 1e-5)
  }
  expect_equal(update(stiff, stiffsteps = 5)@stiffsteps, 5)
})

test_that("stiffsteps does not stop a model that is not stiff", {
  mod <- mcode("rk-nonstiff", '
  $PARAM CL = 1, V = 20, KA = 1
  $CMT GUT CENT
  $ODE
  dxdt_GUT = -KA * GUT;
  dxdt_CENT = KA * GUT - CL / V * CENT;
  ', quiet = TRUE)
  data <- ev(amt = 100, ii = 24, addl = 20)
  ref <- mrgsim_df(mod, data, end = 500, delta = 0.5)
  for(solver in c("tsit", "vern")) {
    out <- mrgsim_df(
      mod,
      data,
      end = 500,
      delta = 0.5,
      solver = solver,
      stiffsteps = 5
    )
    expect_equal(out$CENT, ref$CENT, tolerance = 1e-5)
  }
})

test_that("the clock and the state take the same step at a large time origin", {
  clock <- mcode("rk-clock", '
  $INIT X = 1
  $ODE
  dxdt_X = 1024;
  ', quiet = TRUE)
  for(solver in c("tsit", "vern")) {
    for(origin in c(0, 2^30)) {
      d <- data.frame(ID = 1, time = origin + c(0, 1/1024))
      x <- mrgsim_df(clock, data = d, solver = solver, hmax = 1e-6)
      expect_equal(x$X[2], 2, tolerance = 1e-8)
    }
  }
})

test_that("a non-finite dense output value is an error", {
  dense <- mcode("rk-dense-nan", '
  $INIT X = 1
  $ODE
  dxdt_X = (SOLVERTIME > 0.285 && SOLVERTIME < 0.295) ? std::nan("") : 1.0;
  ', quiet = TRUE)
  x <- capture.output(
    res <- try(mrgsim_df(dense, solver = "vern", hmin = 1, hmax = 1, 
                         delta = 0.5, end = 1), silent = TRUE), 
    type = "message"
  )
  expect_s3_class(res, "try-error")
  expect_match(paste(x, collapse = "\n"), "vern returned with negative istate: -10")
})

test_that("a landing step may be shorter than hmin", {
  land <- mcode("rk-land-hmin", '
  $CMT X
  $ODE
  dxdt_X = (SOLVERTIME > 0.05 && X < 1) ? std::nan("") : 1.0;
  ', quiet = TRUE)
  d <- data.frame(
    ID = 1,
    time = c(0, 0.05, 0.2),
    evid = c(0, 1, 0),
    cmt = 1,
    amt = c(0, 10, 0)
  )
  for(solver in c("tsit", "vern")) {
    for(hmin in c(0, 0.1)) {
      x <- mrgsim_df(land, data = d, solver = solver, hmin = hmin)
      expect_equal(x$X, c(0, 10.05, 10.2), tolerance = 1e-8)
    }
  }
})

test_that("a rejected step at a large time origin does not retry forever", {
  m <- mcode("rk-reject-clock", '
  $GLOBAL
  int calls = 0;
  $MAIN
  if(NEWIND <= 1) calls = 0;
  $INIT X = 1
  $ODE
  if(++calls > 2000) throw std::runtime_error("2000 derivative calls");
  dxdt_X = SOLVERTIME > 1073741824.0 ? 1.0 : 0.0;
  ', quiet = TRUE)
  u <- 2^-22
  d <- data.frame(ID = 1, time = 2^30 + c(0, 16 * u))
  for(solver in c("tsit", "vern")) {
    scale <- switch(solver, tsit = 0.0052844325, vern = 0.0349533268)
    x <- capture.output(
      res <- try(mrgsim_df(m, data = d, solver = solver, hmax = u, maxsteps = 4,
                           rtol = 0, atol = scale * u / 2), silent = TRUE),
      type = "message"
    )
    expect_s3_class(res, "try-error")
    expect_false(grepl("2000 derivative calls", paste(res, collapse = "")))
    expect_match(paste(x, collapse = "\n"), "negative istate: -2")
  }
})

test_that("a rejected landing step shorter than hmin does not pass the event", {
  m <- mcode("rk-reject-land", '
  $INIT X = 1
  $ODE
  if(SOLVERTIME > 0.05) throw std::runtime_error("pre-dose call past target");
  dxdt_X = 40 * X;
  ', quiet = TRUE)
  d <- data.frame(
    ID = 1,
    time = c(0, 0.05),
    evid = c(0, 1),
    amt = c(0, 10),
    cmt = 1
  )
  for(solver in c("tsit", "vern")) {
    x <- capture.output(
      res <- try(mrgsim_df(m, data = d, solver = solver, hmin = 0.1), 
                 silent = TRUE), 
      type = "message"
    )
    expect_s3_class(res, "try-error")
    expect_false(grepl("pre-dose call", paste(res, collapse = "")))
    expect_match(paste(x, collapse = "\n"), "negative istate: -2")
  }
})

test_that("steps capped by hmax stay ineligible for stiffness detection", {
  m <- mcode("rk-rounded-cap", '
  $INIT X = 1
  $PARAM K = 34
  $ODE
  dxdt_X = -K * X;
  ', quiet = TRUE)
  for(solver in c("tsit", "vern")) {
    k <- if(solver == "tsit") 33 else 43.5
    out <- mrgsim_df(
      m,
      solver = solver,
      param = list(K = k),
      hmin = 0.1,
      hmax = 0.1,
      stiffsteps = 1,
      rtol = 1e-2,
      atol = 10,
      delta = 1,
      end = 2
    )
    expect_equal(nrow(out), 3)
  }
})

test_that("a non-finite interpolated state is an error", {
  m <- mcode("rk-overflow-dense", '
  $INIT X = 1
  $ODE
  dxdt_X = SOLVERTIME == 2.5 ? 1e308 : 0;
  ', quiet = TRUE)
  x <- capture.output(
    res <- try(mrgsim_df(m, solver = "vern", hmin = 20, hmax = 20, delta = 5, 
                         end = 20), silent = TRUE), 
    type = "message"
  )
  expect_s3_class(res, "try-error")
  expect_match(paste(x, collapse = "\n"), "negative istate: -10")
})
