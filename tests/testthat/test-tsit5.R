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

mod_pkpd <- mcode("tsit5-pkpd", '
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
  mod <- update(mod_pkpd, solver = "tsit5")
  expect_identical(mod@solver, "tsit5")
  expect_error(update(mod_pkpd, solver = "foo"), "solver must be")
  expect_error(update(mod_pkpd, solver = c("lsoda", "tsit5")), "solver must be")
  expect_identical(update(mod_pkpd, solver = "rodas5p")@solver, "rodas5p")
  expect_match(capture.output(show(mod)), "solver: tsit5", all = FALSE)
  expect_false(any(grepl("solver: lsoda", capture.output(show(mod_pkpd)))))
})

test_that("tsit5 matches the closed form solution", {
  pk <- mcode("tsit5-pk", '
  $PARAM CL = 1.1, V = 20, KA = 1.3
  $PKMODEL cmt = "GUT CENT", depot = TRUE
  ', quiet = TRUE)
  ode <- mcode("tsit5-ode", '
  $PARAM CL = 1.1, V = 20, KA = 1.3
  $CMT GUT CENT
  $ODE
  dxdt_GUT = -KA * GUT;
  dxdt_CENT = KA * GUT - (CL / V) * CENT;
  ', quiet = TRUE)
  e <- ev(amt = 100, ii = 12, addl = 6)
  ref <- mrgsim(pk, events = e, end = 96, delta = 0.1, output = "df")
  ode <- update(ode, solver = "tsit5", rtol = 1e-10, atol = 1e-10)
  out <- mrgsim(ode, events = e, end = 96, delta = 0.1, output = "df")
  expect_lt(max_rel_diff(out, ref, c("GUT", "CENT")), 1e-8)
})

test_that("error decreases at about the tolerance", {
  e <- ev(amt = 100, ii = 12, addl = 6)
  ref <- mrgsim(update(mod_pkpd, rtol = 1e-12, atol = 1e-12), events = e, 
                end = 96, delta = 0.1, output = "df")
  err <- vapply(c(1e-4, 1e-6, 1e-8), function(tol) {
    mod <- update(mod_pkpd, solver = "tsit5", rtol = tol, atol = tol)
    out <- mrgsim(mod, events = e, end = 96, delta = 0.1, output = "df")
    max_rel_diff(out, ref, cols_pkpd)
  }, numeric(1))
  expect_true(all(diff(err) < 0))
  expect_lt(err[1], 1e-3)
  expect_lt(err[3], 1e-6)
})

test_that("tsit5 agrees with lsoda on dosing scenarios", {
  # The scenario model switches KA at a model time with no restart, which 
  # makes the answer depend on how each solver steps; move it out of range
  mod <- param(devtran_scenario_model(), MT = 1e6)
  mod <- update(mod, rtol = 1e-9, atol = 1e-9)
  modt <- update(mod, solver = "tsit5")
  for(sc in names(devtran_scenarios())) {
    scenario <- devtran_scenarios()[[sc]]
    a <- devtran_scenario_run(mod, scenario)
    b <- devtran_scenario_run(modt, scenario)
    expect_identical(dim(a), dim(b))
    expect_identical(a[, "time"], b[, "time"], info = sc)
    expect_lt(max_rel_diff(b, a, c("GUT", "CENT")), 1e-6)
  }
})

test_that("tsit5 handles many ids, idata and tiny intervals", {
  idata <- data.frame(ID = 1:6, CL = seq(0.5, 3, length.out = 6))
  e <- ev(amt = 100, ii = 12, addl = 5)
  args <- list(events = e, idata = idata, end = 72, delta = 0.25, 
               output = "df")
  a <- do.call(mrgsim, c(list(update(mod_pkpd, rtol = 1e-9, atol = 1e-9)), args))
  b <- do.call(mrgsim, c(list(update(mod_pkpd, rtol = 1e-9, atol = 1e-9, solver = "tsit5")), args))
  expect_identical(a$ID, b$ID)
  expect_lt(max_rel_diff(b, a, cols_pkpd), 1e-6)
  
  # No state leaks from one individual to the next
  one <- mrgsim(update(mod_pkpd, solver = "tsit5"), events = e, 
                idata = idata[4, ], end = 72, delta = 0.25, output = "df")
  both <- b <- mrgsim(update(mod_pkpd, solver = "tsit5"), events = e, 
                      idata = idata, end = 72, delta = 0.25, output = "df")
  both <- both[both$ID == 4, ]
  expect_equal(one$CENT, both$CENT)
})

test_that("tsit5 follows time-varying covariates", {
  mod <- mcode("tsit5-cov", '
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
    b <- mrgsim_d(update(mod, solver = "tsit5"), data, obsaug = TRUE, 
                  nocb = nocb, output = "df", end = -1)
    expect_equal(a$time, b$time)
    expect_lt(max_rel_diff(b, a, c("GUT", "CENT")), 1e-6)
  }
})

test_that("tsit5 with custom tolerances and hmax", {
  mod <- use_custom_tol(update(mod_pkpd, solver = "tsit5"))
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

test_that("tsit5 reports failures", {
  # The solver writes its report to stderr and then errors
  quiet_try <- function(expr) {
    msg <- capture.output(res <- try(expr, silent = TRUE), type = "message")
    list(result = res, message = paste(msg, collapse = "\n"))
  }
  stiff <- mcode("tsit5-stiff", '
  $PARAM K = 1e6
  $CMT A B
  $ODE
  dxdt_A = -K * (A - B);
  dxdt_B = 1 - B;
  ', quiet = TRUE)
  mod <- update(stiff, solver = "tsit5", maxsteps = 100)
  x <- quiet_try(mrgsim(mod, init = list(A = 1), end = 10))
  expect_s3_class(x$result, "try-error")
  expect_match(as.character(x$result), "simulation terminated")
  expect_match(x$message, "tsit5 returned with negative istate: -1")
  expect_match(x$message, "solver = \"rodas5p\" or \"lsoda\"", fixed = TRUE)
  
  # The stiff model is fine with lsoda
  out <- mrgsim(update(stiff, maxsteps = 5000), init = list(A = 1), end = 10)
  expect_true(all(is.finite(out$A)))
  
  bad <- mcode("tsit5-nan", '
  $CMT A
  $ODE
  dxdt_A = log(-1.0 * (1 + A));
  ', quiet = TRUE)
  x <- quiet_try(mrgsim(update(bad, solver = "tsit5"), init = list(A = 1)))
  expect_s3_class(x$result, "try-error")
  expect_match(x$message, "non-finite")
})

test_that("tsit5 is ignored when the model uses a closed form solution", {
  pk <- mcode("tsit5-pk2", '
  $PARAM CL = 1.1, V = 20, KA = 1.3
  $PKMODEL cmt = "GUT CENT", depot = TRUE
  ', quiet = TRUE)
  e <- ev(amt = 100, ii = 12, addl = 3)
  a <- mrgsim(pk, events = e, output = "df")
  b <- mrgsim(update(pk, solver = "tsit5"), events = e, output = "df")
  expect_identical(a, b)
})

test_that("values computed in $ODE reflect the state at each record", {
  # init_derivs() runs the model after every advance so that $GLOBAL values 
  # set in $ODE are current in $TABLE; tsit5 reuses its last stage for this 
  # when a step lands on the record time and calls the model otherwise
  mod <- mcode("tsit5-global", '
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
  for(solver in c("lsoda", "tsit5")) {
    out <- mrgsim(update(mod, solver = solver), events = e, end = 48, 
                  delta = 0.5, output = "df")
    expect_equal(out$CPG, out$CPT, info = solver)
  }
})
