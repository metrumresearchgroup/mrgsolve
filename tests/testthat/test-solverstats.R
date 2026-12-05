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

context("test-solverstats")

solver_table <- '
$TABLE
mrgsolve::solverstats s = self.solver();
capture valid = s.valid;
capture nst = s.nst;
capture nje = s.nje;
capture meth = s.meth;
capture tsw = s.tsw;
capture h = s.h;
capture lam = s.lambda_est;
capture hlam = s.hlambda;
capture lim = s.limiting_cmt;
'

code_stiff <- paste0('
$PARAM KEL = 0.01, KON = 50, KOFF = 1, KSYN = 1, KDEG = 0.1, KINT = 0.05
$CMT CENT TARGET COMPLEX
$MAIN
TARGET_0 = KSYN/KDEG;
$ODE
double bind = KON*CENT*TARGET - KOFF*COMPLEX;
dxdt_CENT    = -KEL*CENT - bind;
dxdt_TARGET  = KSYN - KDEG*TARGET - bind;
dxdt_COMPLEX = bind - KINT*COMPLEX;
', solver_table)

code_easy <- paste0('
$PARAM CL = 1, V = 20, KA = 1.2
$CMT GUT CENT
$ODE
dxdt_GUT = -KA*GUT;
dxdt_CENT = KA*GUT - (CL/V)*CENT;
', solver_table)

code_pk <- paste0('
$PARAM CL = 1, V = 20, KA = 1.2
$PKMODEL cmt = "GUT CENT", depot = TRUE
', solver_table)

mod_stiff <- mcode("solverstats-stiff", code_stiff)
mod_easy <- mcode("solverstats-easy", code_easy)
mod_pk <- mcode("solverstats-pk", code_pk)

test_that("solver stats are reported for a stiff model", {
  out <- mrgsim_df(mod_stiff, events = ev(amt = 100, ii = 24, addl = 1),
                   end = 48, delta = 2)
  after <- out[out$time > 0, ]
  expect_true(all(out$valid == 1))
  expect_true(all(after$meth == 2))
  expect_true(all(after$nje > 0))
  expect_true(all(after$lam > 100))
  expect_equal(after$hlam, abs(after$h) * after$lam)
  expect_true(all(after$lim %in% 1:3))
  # counts restart at the dose at 24
  expect_lt(out$nst[out$time==26], out$nst[out$time==24])
  expect_true(all(out$tsw[out$time >= 26] > 24))
})

test_that("non-stiff model stays on the Adams method", {
  out <- mrgsim_df(mod_easy, events = ev(amt = 100), end = 24, delta = 2)
  after <- out[out$time > 0, ]
  expect_true(all(after$valid == 1))
  expect_true(all(after$meth == 1))
  expect_true(all(after$nje == 0))
  expect_true(all(after$lim %in% 1:2))
})

test_that("solver stats are not valid for closed-form models", {
  out <- mrgsim_df(mod_pk, events = ev(amt = 100), end = 4)
  expect_true(all(out$valid == 0))
  expect_true(all(out$nst == 0))
  expect_true(all(is.nan(out$lam)))
})

test_that("ode_jacobian() runs models that call self.solver()", {
  J <- ode_jacobian(mod_stiff, y = c(CENT = 10, TARGET = 1, COMPLEX = 1))
  expect_equal(dim(J), c(3L, 3L))
})
