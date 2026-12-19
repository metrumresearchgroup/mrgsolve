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

mod_pkpd <- mcode("vern7-pkpd", '
$PARAM CL = 1.1, V = 20, KA = 1.3, KIN = 10, KOUT = 2, IC50 = 2
$CMT GUT CENT RESP
$MAIN RESP_0 = KIN / KOUT;
$ODE
double CP = CENT / V;
dxdt_GUT = -KA * GUT;
dxdt_CENT = KA * GUT - (CL / V) * CENT;
dxdt_RESP = KIN * (1 - CP / (IC50 + CP)) - KOUT * RESP;
', quiet = TRUE)

cols_pkpd <- c("GUT", "CENT", "RESP")

test_that("solver slot defaults to lsoda and can be updated", {
  expect_identical(mod_pkpd@solver, "lsoda")
  mod <- update(mod_pkpd, solver = "vern7")
  expect_identical(mod@solver, "vern7")
  expect_error(update(mod_pkpd, solver = "foo"), "solver must be")
  expect_error(update(mod_pkpd, solver = c("lsoda", "vern7")), "solver must be")
  expect_match(capture.output(show(mod)), "^  vern7:", all = FALSE)
  expect_match(capture.output(show(mod_pkpd)), "^  lsoda:", all = FALSE)
})

test_that("vern7 matches the closed form solution", {
  pk <- mcode("vern7-pk", '
  $PARAM CL = 1.1, V = 20, KA = 1.3
  $PKMODEL cmt = "GUT CENT", depot = TRUE
  ', quiet = TRUE)
  ode <- mcode("vern7-ode", '
  $PARAM CL = 1.1, V = 20, KA = 1.3
  $CMT GUT CENT
  $ODE
  dxdt_GUT = -KA * GUT;
  dxdt_CENT = KA * GUT - (CL / V) * CENT;
  ', quiet = TRUE)
  e <- ev(amt = 100, ii = 12, addl = 6)
  ref <- mrgsim(pk, events = e, end = 96, delta = 0.1, output = "df")
  ode <- update(ode, solver = "vern7", rtol = 1e-10, atol = 1e-10)
  out <- mrgsim(ode, events = e, end = 96, delta = 0.1, output = "df")
  expect_lt(max_rel_diff(out, ref, c("GUT", "CENT")), 1e-8)
})

test_that("error decreases at about the tolerance", {
  e <- ev(amt = 100, ii = 12, addl = 6)
  ref <- mrgsim(update(mod_pkpd, rtol = 1e-12, atol = 1e-12), events = e, 
                end = 96, delta = 0.1, output = "df")
  err <- vapply(c(1e-4, 1e-6, 1e-8), function(tol) {
    mod <- update(mod_pkpd, solver = "vern7", rtol = tol, atol = tol)
    out <- mrgsim(mod, events = e, end = 96, delta = 0.1, output = "df")
    max_rel_diff(out, ref, cols_pkpd)
  }, numeric(1))
  expect_true(all(diff(err) < 0))
  expect_lt(err[1], 1e-3)
  expect_lt(err[3], 1e-6)
})

# Compare vern7 to lsoda on the house model for one dosing scenario at each recsort
expect_vern7_matches_lsoda <- function(..., obsaug = FALSE) {
  mod <- update(zero_re(house()), rtol = 1e-9, atol = 1e-9)
  modt <- update(mod, solver = "vern7")
  for(recsort in 1:4) {
    args <- list(..., recsort = recsort, obsaug = obsaug, end = 48, delta = 0.5, 
                 output = "df")
    a <- do.call(mrgsim, c(list(mod), args))
    b <- do.call(mrgsim, c(list(modt), args))
    info <- paste("recsort", recsort)
    expect_identical(dim(a), dim(b), info = info)
    expect_identical(a$time, b$time, info = info)
    expect_lt(max_rel_diff(b, a, c("GUT", "CENT", "RESP")), 1e-6)
  }
}

test_that("vern7 agrees with lsoda: bolus", {
  expect_vern7_matches_lsoda(events = ev(amt = 100, cmt = 1, ii = 12, addl = 3))
})

test_that("vern7 agrees with lsoda: infusion", {
  expect_vern7_matches_lsoda(
    events = ev(amt = 100, cmt = 2, rate = 50, ii = 12, addl = 3)
  )
})

test_that("vern7 agrees with lsoda: reset", {
  data <- data.frame(
    ID = c(1, 1, 2, 2), time = c(0, 30, 0, 30), evid = c(1, 3, 1, 3),
    cmt = 1, amt = c(100, 0, 200, 0), ii = c(12, 0, 12, 0), 
    addl = c(1, 0, 1, 0)
  )
  expect_vern7_matches_lsoda(data = data, obsaug = TRUE)
})

test_that("vern7 agrees with lsoda: reset and dose", {
  data <- data.frame(
    ID = c(1, 1, 2, 2), time = c(0, 30, 0, 30), evid = c(1, 4, 1, 4),
    cmt = 1, amt = c(100, 50, 200, 100), rate = c(0, 0, 0, 25),
    ii = c(12, 0, 12, 0), addl = c(1, 0, 1, 0)
  )
  expect_vern7_matches_lsoda(data = data, obsaug = TRUE)
})

test_that("vern7 agrees with lsoda: steady state", {
  expect_vern7_matches_lsoda(
    events = ev(amt = 100, cmt = 1, ii = 12, addl = 2, ss = 1, time = 6)
  )
})

test_that("vern7 handles many ids, idata and tiny intervals", {
  idata <- data.frame(ID = 1:6, CL = seq(0.5, 3, length.out = 6))
  e <- ev(amt = 100, ii = 12, addl = 5)
  args <- list(events = e, idata = idata, end = 72, delta = 0.25, output = "df")
  a <- do.call(mrgsim, c(list(update(mod_pkpd, rtol = 1e-9, atol = 1e-9)), args))
  b <- do.call(mrgsim, c(list(update(mod_pkpd, rtol = 1e-9, atol = 1e-9, solver = "vern7")), args))
  expect_identical(a$ID, b$ID)
  expect_lt(max_rel_diff(b, a, cols_pkpd), 1e-6)
  
  # No state leaks from one individual to the next
  one <- mrgsim(update(mod_pkpd, solver = "vern7"), events = e, 
                idata = idata[4, ], end = 72, delta = 0.25, output = "df")
  both <- b <- mrgsim(update(mod_pkpd, solver = "vern7"), events = e, 
                      idata = idata, end = 72, delta = 0.25, output = "df")
  both <- both[both$ID == 4, ]
  expect_equal(one$CENT, both$CENT)
})

test_that("vern7 follows time-varying covariates", {
  mod <- mcode("vern7-cov", '
  $PARAM CL = 1, V = 20, KA = 1, WT = 70
  $CMT GUT CENT
  $MAIN double CLi = CL * pow(WT / 70, 0.75);
  $ODE
  dxdt_GUT = -KA * GUT;
  dxdt_CENT = KA * GUT - (CLi / V) * CENT;
  ', quiet = TRUE)
  mod <- update(mod, rtol = 1e-9, atol = 1e-9)
  data <- data.frame(
    ID = 1, time = c(0, 0, 3, 7, 11, 20, 30), 
    evid = c(1, 0, 0, 0, 0, 1, 0), amt = c(100, 0, 0, 0, 0, 100, 0),
    cmt = 1, WT = c(70, 70, 55, 55, 90, 90, 40)
  )
  for(nocb in c(TRUE, FALSE)) {
    a <- mrgsim_d(mod, data, obsaug = TRUE, nocb = nocb, output = "df", 
                  end = -1)
    b <- mrgsim_d(update(mod, solver = "vern7"), data, obsaug = TRUE, 
                  nocb = nocb, output = "df", end = -1)
    expect_equal(a$time, b$time)
    expect_lt(max_rel_diff(b, a, c("GUT", "CENT")), 1e-6)
  }
})

test_that("vern7 with custom tolerances and hmax", {
  mod <- use_custom_tol(update(mod_pkpd, solver = "vern7"))
  mod@vec_rtol[] <- 1e-8
  mod@vec_atol[] <- 1e-8
  e <- ev(amt = 100)
  a <- mrgsim(update(mod_pkpd, rtol = 1e-8, atol = 1e-8), events = e, 
              output = "df")
  b <- mrgsim(mod, events = e, output = "df")
  expect_lt(max_rel_diff(b, a, cols_pkpd), 1e-6)
  
  b <- mrgsim(update(mod, hmax = 0.1), events = e, output = "df")
  expect_lt(max_rel_diff(b, a, cols_pkpd), 1e-6)
})

test_that("vern7 reports failures", {
  # The solver writes its report to stderr and then errors
  quiet_try <- function(expr) {
    msg <- capture.output(res <- try(expr, silent = TRUE), type = "message")
    list(result = res, message = paste(msg, collapse = "\n"))
  }
  stiff <- mcode("vern7-stiff", '
  $PARAM K = 1e6
  $CMT A B
  $ODE
  dxdt_A = -K * (A - B);
  dxdt_B = 1 - B;
  ', quiet = TRUE)
  mod <- update(stiff, solver = "vern7", maxsteps = 100)
  x <- quiet_try(mrgsim(mod, init = list(A = 1), end = 10))
  expect_s3_class(x$result, "try-error")
  expect_match(as.character(x$result), "simulation terminated")
  expect_match(x$message, "vern7 returned with negative istate: -1")
  expect_match(x$message, "solver = \"lsoda\"", fixed = TRUE)
  
  # The stiff model is fine with lsoda
  out <- mrgsim(update(stiff, maxsteps = 5000), init = list(A = 1), end = 10)
  expect_true(all(is.finite(out$A)))
  
  bad <- mcode("vern7-nan", '
  $CMT A
  $ODE
  dxdt_A = log(-1.0 * (1 + A));
  ', quiet = TRUE)
  x <- quiet_try(mrgsim(update(bad, solver = "vern7"), init = list(A = 1)))
  expect_s3_class(x$result, "try-error")
  expect_match(x$message, "non-finite")
})

test_that("vern7 is ignored when the model uses a closed form solution", {
  pk <- mcode("vern7-pk2", '
  $PARAM CL = 1.1, V = 20, KA = 1.3
  $PKMODEL cmt = "GUT CENT", depot = TRUE
  ', quiet = TRUE)
  e <- ev(amt = 100, ii = 12, addl = 3)
  a <- mrgsim(pk, events = e, output = "df")
  b <- mrgsim(update(pk, solver = "vern7"), events = e, output = "df")
  expect_identical(a, b)
})

test_that("values computed in $ODE reflect the state at each record", {
  # init_derivs() runs the model after every advance so that $GLOBAL values 
  # set in $ODE are current in $TABLE; vern7 reuses its last stage for this 
  # when a step lands on the record time and calls the model otherwise
  mod <- mcode("vern7-global", '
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
  for(solver in c("lsoda", "vern7")) {
    out <- mrgsim(update(mod, solver = solver), events = e, end = 48, 
                  delta = 0.5, output = "df")
    expect_equal(out$CPG, out$CPT, info = solver)
  }
})

test_that("vern7 gives the same answer whatever output times are asked for", {
  # Output inside a step comes from the dense output; output at other times
  # lands steps on them; both should agree at the shared times
  e <- ev(amt = 100, ii = 12, addl = 13)
  mod <- update(mod_pkpd, solver = "vern7", rtol = 1e-9, atol = 1e-9)
  a <- mrgsim(mod, events = e, end = 168, delta = 1, output = "df")
  b <- mrgsim(mod, events = e, end = 168, delta = 0.25, output = "df")
  b <- b[b$time %in% a$time, ]
  expect_identical(nrow(a), nrow(b))
  expect_lt(max_rel_diff(b, a, cols_pkpd), 1e-7)
})
