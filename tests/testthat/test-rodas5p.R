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

quiet_try <- function(expr) {
  msg <- capture.output(res <- try(expr, silent = TRUE), type = "message")
  list(result = res, message = paste(msg, collapse = "\n"))
}

# Target-mediated disposition with fast binding: stiff
mod_tmdd <- mcode("rodas5p-tmdd", '
$PARAM KEL = 0.1, KON = 10, KOFF = 1, KINT = 0.1, KSYN = 1, KDEG = 0.1
$CMT L R C
$MAIN R_0 = KSYN / KDEG;
$ODE
double bind = KON * L * R;
dxdt_L = -KEL * L - bind + KOFF * C;
dxdt_R = KSYN - KDEG * R - bind + KOFF * C;
dxdt_C = bind - KOFF * C - KINT * C;
', quiet = TRUE)

cols_tmdd <- c("L", "R", "C")

test_that("rodas5p can be selected and validated", {
  mod <- update(mod_tmdd, solver = "rodas5p")
  expect_identical(mod@solver, "rodas5p")
  expect_match(capture.output(show(mod)), "solver: rodas5p", all = FALSE)
  expect_error(update(mod_tmdd, solver = "rodas"), "solver must be")
})

test_that("rodas5p matches the closed form solution", {
  pk <- mcode("rodas5p-pk", '
  $PARAM CL = 1.1, V = 20, KA = 1.3
  $PKMODEL cmt = "GUT CENT", depot = TRUE
  ', quiet = TRUE)
  ode <- mcode("rodas5p-ode", '
  $PARAM CL = 1.1, V = 20, KA = 1.3
  $CMT GUT CENT
  $ODE
  dxdt_GUT = -KA * GUT;
  dxdt_CENT = KA * GUT - (CL / V) * CENT;
  ', quiet = TRUE)
  e <- ev(amt = 100, ii = 12, addl = 6)
  ref <- mrgsim(pk, events = e, end = 96, delta = 0.1, output = "df")
  ode <- update(ode, solver = "rodas5p", rtol = 1e-9, atol = 1e-9)
  out <- mrgsim(ode, events = e, end = 96, delta = 0.1, output = "df")
  expect_lt(max_rel_diff(out, ref, c("GUT", "CENT")), 1e-7)
})

test_that("rodas5p follows a model that depends on time", {
  # dA/dt = -k (1 + 0.5 sin(t)) A, so A(t) = A0 exp(-k (t + 0.5 (1 - cos t)))
  mod <- mcode("rodas5p-time", '
  $PARAM K = 0.4
  $CMT A
  $ODE
  dxdt_A = -K * (1 + 0.5 * sin(SOLVERTIME)) * A;
  ', quiet = TRUE)
  mod <- update(mod, solver = "rodas5p", rtol = 1e-9, atol = 1e-9)
  out <- mrgsim(mod, events = ev(amt = 100), end = 24, delta = 0.1, 
                output = "df")
  out <- out[out$time > 0, ]
  expect_lt(
    max(abs(out$A - 100 * exp(-0.4 * (out$time + 0.5 * (1 - cos(out$time)))))), 
    1e-5
  )
})

test_that("rodas5p agrees with lsoda on a stiff model with frequent dosing", {
  e <- ev(amt = 100, ii = 1, addl = 47)
  args <- list(events = e, end = 60, delta = 0.1, output = "df")
  ref <- do.call(mrgsim, c(list(update(mod_tmdd, rtol = 1e-10, atol = 1e-10)), args))
  out <- do.call(mrgsim, c(list(update(mod_tmdd, rtol = 1e-6, atol = 1e-6, 
                                       solver = "rodas5p")), args))
  expect_lt(max_rel_diff(out, ref, cols_tmdd), 1e-5)
  # More accurate than the tolerance asks for, and than lsoda at the same one
  lsoda <- do.call(mrgsim, c(list(update(mod_tmdd, rtol = 1e-6, atol = 1e-6)), args))
  expect_lt(max_rel_diff(out, ref, cols_tmdd), max_rel_diff(lsoda, ref, cols_tmdd))
})

test_that("rodas5p agrees with lsoda on dosing scenarios", {
  # See test-tsit5.R: the scenario model switches KA at a model time with no 
  # restart; move it out of range so the answer is well defined
  mod <- param(devtran_scenario_model(), MT = 1e6)
  mod <- update(mod, rtol = 1e-9, atol = 1e-9)
  modr <- update(mod, solver = "rodas5p")
  for(sc in names(devtran_scenarios())) {
    scenario <- devtran_scenarios()[[sc]]
    a <- devtran_scenario_run(mod, scenario)
    b <- devtran_scenario_run(modr, scenario)
    expect_identical(dim(a), dim(b))
    expect_identical(a[, "time"], b[, "time"], info = sc)
    expect_lt(max_rel_diff(b, a, c("GUT", "CENT")), 1e-6)
  }
})

test_that("rodas5p handles many ids and does not leak state between them", {
  idata <- data.frame(ID = 1:6, KON = c(1, 2, 5, 10, 20, 50))
  e <- ev(amt = 100, ii = 6, addl = 7)
  args <- list(events = e, idata = idata, end = 48, delta = 0.25, 
               output = "df")
  tol <- list(rtol = 1e-8, atol = 1e-8)
  a <- do.call(mrgsim, c(list(do.call(update, c(list(mod_tmdd), tol))), args))
  b <- do.call(mrgsim, c(list(do.call(update, c(list(mod_tmdd, solver = "rodas5p"), tol))), args))
  expect_identical(a$ID, b$ID)
  expect_lt(max_rel_diff(b, a, cols_tmdd), 1e-5)
  
  one <- mrgsim(update(mod_tmdd, solver = "rodas5p"), events = e, 
                idata = idata[4, ], end = 48, delta = 0.25, output = "df")
  both <- b[b$ID == 4, ]
  expect_equal(one$C, update(mod_tmdd, solver = "rodas5p") %>% 
                 mrgsim(events = e, idata = idata, end = 48, delta = 0.25, 
                        output = "df") %>% filter(ID == 4) %>% pull(C))
})

test_that("rodas5p follows time-varying covariates", {
  mod <- mcode("rodas5p-cov", '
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
    b <- mrgsim_d(update(mod, solver = "rodas5p"), data, obsaug = TRUE, 
                  nocb = nocb, output = "df", end = -1)
    expect_equal(a$time, b$time)
    expect_lt(max_rel_diff(b, a, c("GUT", "CENT")), 1e-6)
  }
})

test_that("rodas5p with custom tolerances and hmax", {
  mod <- use_custom_tol(update(mod_tmdd, solver = "rodas5p"))
  mod@vec_rtol[] <- 1e-8
  mod@vec_atol[] <- 1e-8
  e <- ev(amt = 100)
  a <- mrgsim(update(mod_tmdd, rtol = 1e-8, atol = 1e-8), events = e, 
              output = "df")
  b <- mrgsim(mod, events = e, output = "df")
  expect_lt(max_rel_diff(b, a, cols_tmdd), 1e-5)
  b <- mrgsim(update(mod, hmax = 0.1), events = e, output = "df")
  expect_lt(max_rel_diff(b, a, cols_tmdd), 1e-5)
})

test_that("rodas5p reports failures", {
  mod <- update(mod_tmdd, solver = "rodas5p", maxsteps = 5)
  x <- quiet_try(mrgsim(mod, events = ev(amt = 100), end = 100))
  expect_s3_class(x$result, "try-error")
  expect_match(as.character(x$result), "simulation terminated")
  expect_match(x$message, "rodas5p returned with negative istate: -1")
  
  bad <- mcode("rodas5p-nan", '
  $CMT A
  $ODE
  dxdt_A = log(-1.0 * (1 + A));
  ', quiet = TRUE)
  x <- quiet_try(mrgsim(update(bad, solver = "rodas5p"), init = list(A = 1)))
  expect_s3_class(x$result, "try-error")
  expect_match(x$message, "non-finite")
})

test_that("values computed in $ODE reflect the state at each record", {
  mod <- mcode("rodas5p-global", '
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
  out <- mrgsim(update(mod, solver = "rodas5p"), 
                events = ev(amt = 100, ii = 12, addl = 3), end = 48, 
                delta = 0.5, output = "df")
  expect_equal(out$CPG, out$CPT)
})
