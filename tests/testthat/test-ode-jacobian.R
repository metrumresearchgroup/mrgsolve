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
Sys.setenv(R_TESTS="")
options("mrgsolve_mread_quiet"=TRUE)

context("test-ode-jacobian")

code_mm <- '
$PARAM CL = 1, V = 20, KA = 1.5, VMAX = 10, KM = 2
$CMT GUT CENT
$ODE
dxdt_GUT = -KA*GUT;
dxdt_CENT = KA*GUT - (CL/V)*CENT - VMAX*CENT/(KM+CENT);
'
mod_mm <- mcode("jacobian-mm", code_mm)

code_eta <- '
$PARAM CL = 1, V = 20
$OMEGA 0.1
$CMT CENT
$MAIN double CLi = CL*exp(ETA(1));
$ODE dxdt_CENT = -(CLi/V)*CENT*(1+SOLVERTIME);
'
mod_eta <- mcode("jacobian-eta", code_eta)

test_that("jacobian matches analytic values", {
  y <- c(GUT = 30, CENT = 5)
  J <- ode_jacobian(mod_mm, y = y)
  p <- as.list(param(mod_mm))
  an <- rbind(
    c(-p$KA, 0),
    c(p$KA, -p$CL/p$V - p$VMAX*p$KM/(p$KM + y[["CENT"]])^2)
  )
  expect_equal(unname(J[, , drop = FALSE]), an, tolerance = 1e-6)
  expect_equal(dimnames(J), list(c("GUT", "CENT"), c("GUT", "CENT")))
  expect_equal(attr(J, "y"), y)
})

test_that("y can be unnamed, reordered, or a data frame row", {
  J1 <- ode_jacobian(mod_mm, y = c(GUT = 30, CENT = 5))
  J2 <- ode_jacobian(mod_mm, y = c(CENT = 5, GUT = 30))
  J3 <- ode_jacobian(mod_mm, y = c(30, 5))
  J4 <- ode_jacobian(mod_mm, y = data.frame(time = 1, CENT = 5, GUT = 30))
  expect_identical(J1, J2)
  expect_identical(J1, J3)
  expect_identical(J1, J4)
})

test_that("time is taken from y when not passed", {
  row <- data.frame(time = 1, CENT = 10)
  expect_equal(ode_jacobian(mod_eta, y = row)[1,1], -0.1, tolerance = 1e-6)
  row <- data.frame(TIME = 1, CENT = 10)
  expect_equal(ode_jacobian(mod_eta, y = row)[1,1], -0.1, tolerance = 1e-6)
  expect_equal(ode_jacobian(mod_eta, y = c(CENT = 10, time = 1))[1,1], -0.1, 
               tolerance = 1e-6)
  # an explicit time wins, including the default value written out
  row <- data.frame(time = 1, CENT = 10)
  expect_equal(ode_jacobian(mod_eta, y = row, time = 0)[1,1], -0.05, 
               tolerance = 1e-6)
  expect_equal(ode_jacobian(mod_eta, y = row, time = 3)[1,1], -0.2, 
               tolerance = 1e-6)
  # no time in y: default 0
  expect_equal(ode_jacobian(mod_eta, y = c(CENT = 10))[1,1], -0.05, 
               tolerance = 1e-6)
  # still an error for more than one row
  rows <- data.frame(time = 1:2, CENT = 10)
  expect_error(ode_jacobian(mod_eta, y = rows), "exactly one row")
})

test_that("model initial conditions are used when y is NULL", {
  mod <- init(mod_mm, GUT = 7, CENT = 3)
  J <- ode_jacobian(mod)
  expect_equal(attr(J, "y"), c(GUT = 7, CENT = 3))
})

test_that("the model is simulated to time when y is NULL", {
  e <- ev(amt = 100, ii = 12, addl = 1)
  out <- mrgsim(mod_mm, events = e, end = 24, delta = 0.5, carry_out = "evid")
  out <- as.data.frame(out)
  for(t in c(0, 3, 12, 17.5)) {
    row <- out[out$time == t & out$evid == 0, ][1, ]
    # same output grid, so the solver takes the same steps
    expect_equal(
      ode_jacobian(mod_mm, time = t, events = e, end = 24, delta = 0.5),
      ode_jacobian(mod_mm, y = row, time = t)
    )
  }
  # without events, the initial conditions are advanced to time
  mod <- init(mod_mm, GUT = 7, CENT = 3)
  out <- as.data.frame(mrgsim(mod, end = 2))
  J <- ode_jacobian(mod, time = 2)
  expect_equal(attr(J, "y"), unlist(out[out$time == 2, c("GUT", "CENT")]))
  # time off the output grid when end / delta are passed
  J <- ode_jacobian(mod_mm, time = 2.25, events = e, end = 24, delta = 1)
  expect_equal(J, ode_jacobian(mod_mm, time = 2.25, events = e))
  # random effects are zero
  set.seed(1)
  a <- ode_jacobian(mod_eta, time = 1, events = ev(amt = 10))
  set.seed(2)
  b <- ode_jacobian(mod_eta, time = 1, events = ev(amt = 10))
  expect_identical(a, b)
  # a dose at time has been given, as in mrgsim() output
  J <- ode_jacobian(mod_mm, time = 12, events = e)
  expect_gt(attr(J, "y")[["GUT"]], 100)
  # time 0 without events: initial conditions
  expect_equal(attr(ode_jacobian(mod, time = 0), "y"), c(GUT = 7, CENT = 3))
})

test_that("parameters and time are passed to the model; ETAs are zero", {
  expect_equal(ode_jacobian(param(mod_mm, KA = 10))[1,1], -10)
  expect_equal(ode_jacobian(mod_eta, y = 10)[1,1], -0.05, tolerance = 1e-6)
  expect_equal(
    ode_jacobian(mod_eta, y = 10, time = 1)[1,1], -0.1, tolerance = 1e-6
  )
})

test_that("bad input is an error", {
  expect_error(ode_jacobian(mod_mm, y = c(GUT = 1)), "missing compartments")
  expect_error(ode_jacobian(mod_mm, y = c(1, 2, 3)), "one value per")
  expect_error(
    ode_jacobian(mod_mm, y = data.frame(GUT = 1:2, CENT = 1:2)),
    "exactly one row"
  )
  expect_error(ode_jacobian(mod_mm, y = "a"), "must be numeric")
  expect_error(ode_jacobian(mod_mm, y = c(1, 2), events = ev(amt = 1)), 
               "only used when `y` is NULL")
  expect_error(ode_jacobian(mod_mm, y = c(1, 2), end = 2), 
               "only used when `y` is NULL")
  expect_error(ode_jacobian(mod_mm, time = 1, nid = 2), "single individual")
  expect_error(ode_jacobian(mod_mm, time = c(1, 2)), "single number")
  mod_pk <- mcode("jacobian-pk", "$PARAM CL=1, V=20\n$PKMODEL cmt = \"CENT\"")
  expect_error(ode_jacobian(mod_pk), "advan 13")
})

test_that("step size floor follows the solver tolerances", {
  code <- '
  $PARAM VMAX = 1e-9, KM = 1e-9, KE = 0.1
  $CMT A C
  $ODE
  dxdt_A = -A;
  dxdt_C = A - VMAX*C/(KM + C) - KE*C;
  '
  mod <- mcode("jacobian-floor", code)
  # defaults: atol / rtol = 1
  expect_equal(mrgsolve:::jacobian_floor(mod), c(1, 1))
  expect_equal(mrgsolve:::jacobian_floor(update(mod, atol = 1e-10)), c(0.01, 0.01))
  # custom tolerances per compartment; floor doesn't go below 1e-6
  tight <- custom_tol(mod, .atol = list(C = 1e-12))
  expect_equal(mrgsolve:::jacobian_floor(tight), c(1, 1e-4))
  tighter <- custom_tol(mod, .atol = list(C = 1e-20))
  expect_equal(mrgsolve:::jacobian_floor(tighter), c(1, 1e-6))
  # tightening rtol or loosening atol never makes the step larger
  rtight <- custom_tol(mod, .rtol = list(C = 1e-12))
  expect_equal(mrgsolve:::jacobian_floor(rtight), c(1, 1))
  expect_equal(mrgsolve:::jacobian_floor(update(mod, atol = 1e-4)), c(1, 1))
  both <- custom_tol(mod, .atol = list(C = 1e-14), .rtol = list(C = 1e-12))
  expect_equal(mrgsolve:::jacobian_floor(both), c(1, 0.01))
  # tiny KM: default step is too big; tightened atol recovers -VMAX/KM - KE
  y <- c(A = 1, C = 0)
  expect_gt(abs(ode_jacobian(mod, y = y)[2, 2] + 1.1), 0.5)
  expect_equal(ode_jacobian(tight, y = y)[2, 2], -1.1, tolerance = 1e-3)
  expect_equal(ode_jacobian(tighter, y = y)[2, 2], -1.1, tolerance = 1e-3)
})
