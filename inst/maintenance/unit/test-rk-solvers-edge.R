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

# Edge-case tests for the explicit Runge-Kutta solvers (tsit and vern).
# General behavior is tested in test-rk-solvers.R.

library(testthat)
library(mrgsolve)
library(dplyr)

Sys.setenv(R_TESTS="")
options("mrgsolve_mread_quiet"=TRUE)

skip_if(
  Sys.getenv("_MRGSOLVE_SKIP_RK_EDGE_TESTS_") == "yes",
  message = "skipping rk solver edge-case tests"
)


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
