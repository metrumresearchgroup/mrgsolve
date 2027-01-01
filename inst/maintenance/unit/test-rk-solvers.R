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

# Tests for the explicit Runge-Kutta solvers (tsit and vern). Comparisons with
# lsoda on the house model are in tests/testthat/test-rk-solvers.R and edge
# cases are in test-rk-solvers-edge.R.
#
# Approach:
# - Solver slot: solver can be set and queried, including for closed form
#   models.
# - Accuracy: check against a closed form (PKMODEL) solution and check that
#   error shrinks as the tolerance is tightened.
# - Closed form models ignore solver; invalid tolerances and step bounds are
#   rejected; $GLOBAL values set in $ODE are current at each record.
# - Stiffness: tsit and vern stop when the model is stiff (stiffsteps) and do
#   not stop when it is not.
# - vern only: output inside a step (dense output) agrees with output when
#   steps are landed on the output times.

library(testthat)
library(mrgsolve)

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
  mod <- mod_ode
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
