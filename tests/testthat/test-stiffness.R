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

context("test-stiffness")

code_lin <- '
$PARAM KA = 1.2, KE = 0.05, KOUT = 2
$CMT GUT CENT RESP
$ODE
dxdt_GUT = -KA*GUT;
dxdt_CENT = KA*GUT - KE*CENT;
dxdt_RESP = 0.1*CENT - KOUT*RESP;
'

code_mm <- '
$PARAM CL = 1, V = 20, KA = 1.5, VMAX = 10, KM = 2
$OMEGA 0.1
$CMT GUT CENT
$MAIN
double KAi = KA * exp(ETA(1));
$ODE
dxdt_GUT = -KAi*GUT;
dxdt_CENT = KAi*GUT - (CL/V)*CENT - VMAX*CENT/(KM+CENT);
'

code_tmdd <- '
$PARAM KEL = 0.01, KON = 50, KOFF = 1, KSYN = 1, KDEG = 0.1, KINT = 0.05
$CMT CENT TARGET COMPLEX
$MAIN
TARGET_0 = KSYN/KDEG;
$ODE
double bind = KON*CENT*TARGET - KOFF*COMPLEX;
dxdt_CENT    = -KEL*CENT - bind;
dxdt_TARGET  = KSYN - KDEG*TARGET - bind;
dxdt_COMPLEX = bind - KINT*COMPLEX;
$TABLE
mrgsolve::solverstats s = self.solver();
capture solver_nst = s.nst;
capture solver_meth = s.meth;
capture solver_lambda = s.lambda_est;
capture solver_lim = s.limiting_cmt;
capture solver_hlambda = s.hlambda;
'

code_defect <- '
$PARAM K = 0.5
$CMT GUT CENT
$ODE
dxdt_GUT = -K*GUT;
dxdt_CENT = K*GUT - K*CENT;
'

mod_lin <- mcode("stiffness-lin", code_lin)
mod_mm <- mcode("stiffness-mm", code_mm)
mod_tmdd <- mcode("stiffness-tmdd", code_tmdd)
mod_defect <- mcode("stiffness-defect", code_defect)

test_that("linear model gives constant rates and ranks", {
  st <- stiffness(mod_lin, events = ev(amt = 100), end = 4)
  expect_is(st, "mrgstiff")
  s <- st$system
  expect_equal(s$lambda_max, rep(2, nrow(s)), tolerance = 1e-6)
  expect_equal(s$lambda_min, rep(0.05, nrow(s)), tolerance = 1e-6)
  expect_equal(s$ratio, rep(40, nrow(s)), tolerance = 1e-6)
  expect_equal(s$growth, rep(-0.05, nrow(s)), tolerance = 1e-6)
  expect_true(all(s$osc == 0))
  expect_true(all(s$fast_cmt == "RESP"))
  c1 <- st$cmt[st$cmt$time == 1, ]
  expect_equal(c1$cmt, c("GUT", "CENT", "RESP"))
  expect_equal(c1$dom_rate, c(1.2, 0.05, 2), tolerance = 1e-6)
  expect_equal(c1$self_rate, c(1.2, 0.05, 2), tolerance = 1e-6)
  expect_equal(c1$rank, c(2L, 3L, 1L))
  e1 <- st$eigen[st$eigen$time == 1, ]
  expect_equal(e1$mode, 1:3)
  expect_equal(e1$re, c(-2, -1.2, -0.05), tolerance = 1e-6)
  expect_equal(e1$rate, c(2, 1.2, 0.05), tolerance = 1e-6)
  expect_true(all(e1$im == 0))
  expect_equal(e1$cmt, c("RESP", "GUT", "CENT"))
  expect_equal(e1$p, rep(1, 3), tolerance = 1e-6)
  expect_equal(nrow(st$eigen), 3 * nrow(st$system))
  expect_is(st$system, "tbl_df")
  expect_is(st$cmt, "tbl_df")
  expect_is(st$eigen, "tbl_df")
  expect_identical(as.data.frame(st), as.data.frame(st$system))
  expect_false(inherits(as.data.frame(st), "tbl_df"))
})

test_that("results match ode_jacobian() and eigen()", {
  mod <- zero_re(mod_mm)
  st <- stiffness(mod, events = ev(amt = 100), end = 24, delta = 4)
  out <- as.data.frame(st$sim)
  for(t in c(4, 12, 24)) {
    row <- out[out$time == t, ][1, ]
    J <- ode_jacobian(mod, y = row, time = t)
    ev <- eigen(J)$values
    s <- st$system[st$system$time == t, ]
    expect_equal(s$lambda_max, max(abs(Re(ev))), tolerance = 1e-8)
    expect_equal(s$growth, max(Re(ev)), tolerance = 1e-8)
    e <- st$eigen[st$eigen$time == t, ]
    ev <- ev[order(-abs(Re(ev)))]
    expect_equal(e$re, Re(ev), tolerance = 1e-8)
    expect_equal(e$im, Im(ev), tolerance = 1e-8)
  }
})

test_that("every time in the model's grid is assessed", {
  mod <- update(mod_lin, end = 10, delta = 2.5, add = c(1.25, 7.75))
  st <- stiffness(mod, events = ev(amt = 100))
  expect_equal(st$system$time, stime(mod))
})

test_that("horizon defaults to ii or the last time", {
  st <- stiffness(mod_lin, events = ev(amt = 100, ii = 12, addl = 1), end = 24)
  expect_equal(st$horizon, 12)
  expect_equal(st$system$index, st$system$lambda_max * 12)
  st <- stiffness(mod_lin, events = ev(amt = 100), end = 24)
  expect_equal(st$horizon, 24)
  st <- stiffness(mod_lin, events = ev(amt = 100), end = 24, horizon = 2)
  expect_equal(st$horizon, 2)
})

test_that("parameters come from the model", {
  st <- stiffness(param(mod_lin, KOUT = 20), events = ev(amt = 100), end = 4)
  expect_equal(st$system$lambda_max, rep(20, 5), tolerance = 1e-6)
})

test_that("simulated without random effects", {
  expect_silent(st <- stiffness(mod_mm, events = ev(amt = 100), end = 4))
  out <- as.data.frame(st$sim)
  ref <- as.data.frame(mrgsim(zero_re(mod_mm), events = ev(amt = 100), end = 4))
  expect_equal(out$CENT, ref$CENT)
  # results don't depend on the random number state
  set.seed(11)
  a <- stiffness(mod_mm, events = ev(amt = 100), end = 4)
  set.seed(22)
  b <- stiffness(mod_mm, events = ev(amt = 100), end = 4)
  expect_identical(a$system, b$system)
})

test_that("only a single individual can be assessed", {
  # `...` goes to update(), which warns about simulation-only arguments
  expect_warning(
    stiffness(mod_lin, events = ev(amt = 100), nid = 2), "nid"
  )
  expect_warning(
    stiffness(mod_lin, idata = data.frame(ID = 1:2)), "idata"
  )
  expect_error(
    stiffness(mod_lin, events = ev(amt = 100, ID = 1:2)), "more than one ID"
  )
  expect_error(stiffness(mod_lin, events = data.frame(amt = 1)), "event object")
  st <- stiffness(mod_lin, events = ev(amt = 100), end = 4)
  expect_false("ID" %in% c(names(st$system), names(st$cmt), names(st$eigen)))
})

test_that("solver statistics captured by the model are added", {
  st <- stiffness(mod_tmdd, events = ev(amt = 100, ii = 24, addl = 1),
                  end = 48, delta = 4)
  s <- st$system
  expect_true(all(c("nst", "meth", "lambda_est", "limiting_cmt", "work") %in%
                    names(s)))
  after <- s[s$time > 0, ]
  expect_true(all(after$meth == 2))
  expect_true(all(after$limiting_cmt %in% c("CENT", "TARGET", "COMPLEX")))
  expect_true(all(after$work >= 0))
  sm <- summary(st)$overall
  expect_equal(nrow(sm), 1)
  expect_true(all(c("total_work", "frac_stiff", "limiting_cmt") %in% names(sm)))
  expect_equal(sm$fast_cmt, "TARGET")
  expect_true(all(after$regime == "bdf"))
  sm <- summary(st)
  expect_equal(sm$work_by_regime$regime, "bdf")
  expect_equal(sm$work_by_regime$share, 1)
  expect_true(all(c("cmt", "fast", "limiting") %in% names(sm$work_by_cmt)))
  expect_true(all(sm$work_by_cmt$fast <= 1))
  expect_equal(sm$overall$stability_work, 0)
})

test_that("regime classification", {
  expect_equal(
    mrgsolve:::solver_regime(meth = c(1, 1, 2, 1, 0), hlambda = c(0.01, 0.4, 5, 0.4, 0),
                  work = c(10, 10, 10, 0, 10)),
    c("accuracy", "stability", "bdf", NA, NA)
  )
})

test_that("most_frequent weights", {
  expect_equal(mrgsolve:::most_frequent(c("a", "b", "b")), "b")
  expect_equal(mrgsolve:::most_frequent(c("a", "b", "b"), c(100, 1, 1)), "a")
  expect_equal(mrgsolve:::most_frequent(c("a", "b"), c(NA, NA)), "a")
  expect_true(is.na(mrgsolve:::most_frequent(NA_character_)))
})

test_that("defective Jacobian gives NA participation", {
  st <- stiffness(mod_defect, events = ev(amt = 100), end = 2)
  expect_equal(st$system$lambda_max, rep(0.5, 3), tolerance = 1e-6)
  expect_true(all(is.na(st$system$fast_cmt)))
  expect_true(all(is.na(st$cmt$dom_rate)))
  expect_true(all(is.na(st$cmt$rank)))
  expect_equal(st$cmt$self_rate, rep(0.5, 6), tolerance = 1e-6)
  expect_equal(st$eigen$re, rep(-0.5, 6), tolerance = 1e-6)
  expect_true(all(is.na(st$eigen$cmt)))
  expect_true(all(is.na(st$eigen$p)))
  expect_equal(nrow(summary(st)$cmt_rank), 0)
})

test_that("summary", {
  st <- stiffness(mod_lin, events = ev(amt = 100), end = 4)
  sm <- summary(st)
  expect_equal(sm$cmt_rank$cmt, c("RESP", "GUT", "CENT"))
  expect_is(sm$overall, "tbl_df")
  expect_is(sm$cmt_rank, "tbl_df")
})

test_that("bad input is an error", {
  mod_pk <- mcode("stiffness-pk", "$PARAM CL=1, V=20\n$PKMODEL cmt = \"CENT\"")
  expect_error(stiffness(mod_pk), "advan 13")
})

test_that("stiffness() output is never rounded", {
  st <- stiffness(update(mod_lin, digits = 2), events = ev(amt = 100), end = 4)
  expect_equal(st$sim@mod@digits, -1)
  st <- stiffness(mod_lin, events = ev(amt = 100), end = 4, digits = 2)
  expect_equal(st$sim@mod@digits, -1)
})

test_that("unrecognized solver_ captures generate a warning", {
  code <- paste0(code_lin, '
$TABLE
capture solver_steps = self.solver().nst;
capture solver_nst = self.solver().nst;
')
  mod <- mcode("stiffness-typo", code)
  expect_warning(
    st <- stiffness(mod, events = ev(amt = 100), end = 4), 
    "solver_steps"
  )
  expect_true("nst" %in% names(st$system))
  expect_false("solver_steps" %in% names(st$system))
})
