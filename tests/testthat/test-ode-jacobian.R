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

test_that("model initial conditions are used when y is NULL", {
  mod <- init(mod_mm, GUT = 7, CENT = 3)
  J <- ode_jacobian(mod)
  expect_equal(attr(J, "y"), c(GUT = 7, CENT = 3))
})

test_that("param, eta, and time are passed to the model", {
  expect_equal(ode_jacobian(mod_mm, param = list(KA = 10))[1,1], -10)
  expect_equal(ode_jacobian(mod_eta, y = 10)[1,1], -0.05, tolerance = 1e-6)
  expect_equal(
    ode_jacobian(mod_eta, y = 10, eta = log(2))[1,1], -0.1, tolerance = 1e-6
  )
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
  expect_error(ode_jacobian(mod_mm, param = c(KA = 10)), "named list")
  expect_error(ode_jacobian(mod_mm, param = list(10)), "named list")
  mod_pk <- mcode("jacobian-pk", "$PARAM CL=1, V=20\n$PKMODEL cmt = \"CENT\"")
  expect_error(ode_jacobian(mod_pk), "advan 13")
})
