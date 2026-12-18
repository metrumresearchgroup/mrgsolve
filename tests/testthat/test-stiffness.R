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
  expect_is(st, "stiffness_tibble")
  s <- st
  expect_equal(s$lambda_max, rep(2, nrow(s)), tolerance = 1e-6)
  expect_equal(s$lambda_min, rep(0.05, nrow(s)), tolerance = 1e-6)
  expect_equal(s$ratio, rep(40, nrow(s)), tolerance = 1e-6)
  expect_equal(s$growth, rep(-0.05, nrow(s)), tolerance = 1e-6)
  expect_true(all(s$osc == 0))
  expect_true(all(s$fast_cmt == "RESP"))
  e1 <- st$eigen[[which(st$time == 1)]]
  expect_equal(e1$mode, 1:3)
  expect_equal(e1$re, c(-2, -1.2, -0.05), tolerance = 1e-6)
  expect_equal(e1$rate, c(2, 1.2, 0.05), tolerance = 1e-6)
  expect_true(all(e1$im == 0))
  expect_equal(e1$cmt, c("RESP", "GUT", "CENT"))
  expect_equal(e1$p, rep(1, 3), tolerance = 1e-6)
  expect_equal(vapply(st$eigen, nrow, 1L), rep(3L, nrow(st)))
  expect_is(st, "tbl_df")
  expect_is(st$eigen[[1]], "tbl_df")
})

test_that("results match the Jacobian and eigen()", {
  mod <- zero_re(mod_mm)
  st <- stiffness(mod, events = ev(amt = 100), end = 24, delta = 4, 
                  jacobian = TRUE)
  for(t in c(4, 12, 24)) {
    J <- st$jacobian[[which(st$time == t)]]
    ev <- eigen(J)$values
    s <- st[st$time == t, ]
    expect_equal(s$lambda_max, max(abs(Re(ev))), tolerance = 1e-8)
    expect_equal(s$growth, max(Re(ev)), tolerance = 1e-8)
    e <- st$eigen[[which(st$time == t)]]
    ev <- ev[order(-abs(Re(ev)))]
    expect_equal(e$re, Re(ev), tolerance = 1e-8)
    expect_equal(e$im, Im(ev), tolerance = 1e-8)
  }
})

test_that("jacobian matches analytic values", {
  mod <- mcode("stiffness-an", '
  $PARAM CL = 1, V = 20, KA = 1.5, VMAX = 10, KM = 2
  $CMT GUT CENT
  $ODE
  dxdt_GUT = -KA*GUT;
  dxdt_CENT = KA*GUT - (CL/V)*CENT - VMAX*CENT/(KM+CENT);
  ')
  expect_false("jacobian" %in% names(stiffness(mod, events = ev(amt = 100))))
  st <- stiffness(mod, events = ev(amt = 100), end = 6, delta = 3, 
                  jacobian = TRUE)
  expect_is(st$jacobian, "list")
  expect_equal(length(st$jacobian), nrow(st))
  out <- as.data.frame(attr(st, "sim"))
  p <- as.list(param(mod))
  for(i in seq_len(nrow(st))) {
    J <- st$jacobian[[i]]
    cent <- out$CENT[out$evid == 0][i]
    an <- rbind(
      c(-p$KA, 0),
      c(p$KA, -p$CL/p$V - p$VMAX*p$KM/(p$KM + cent)^2)
    )
    expect_equal(unname(J), an, tolerance = 1e-6)
    expect_equal(dimnames(J), list(c("GUT", "CENT"), c("GUT", "CENT")))
  }
})

test_that("step size floor follows the solver tolerances", {
  mod <- mcode("stiffness-floor", '
  $PARAM VMAX = 1e-9, KM = 1e-9, KE = 0.1
  $CMT A C
  $ODE
  dxdt_A = -A;
  dxdt_C = A - VMAX*C/(KM + C) - KE*C;
  ')
  tight <- custom_tol(mod, .atol = list(C = 1e-12))
  tighter <- custom_tol(mod, .atol = list(C = 1e-20))
  # tiny KM: default step is too big; tightened atol recovers -VMAX/KM - KE
  j22 <- function(m) {
    st <- stiffness(m, events = ev(amt = 1), end = 1, delta = 1, 
                    jacobian = TRUE)
    st$jacobian[[1]][2, 2]
  }
  expect_gt(abs(j22(mod) + 1.1), 0.5)
  expect_equal(j22(tight), -1.1, tolerance = 1e-3)
  expect_equal(j22(tighter), -1.1, tolerance = 1e-3)
})

test_that("every time in the model's grid is assessed", {
  mod <- update(mod_lin, end = 10, delta = 2.5, add = c(1.25, 7.75))
  st <- stiffness(mod, events = ev(amt = 100))
  expect_equal(st$time, stime(mod))
})

test_that("horizon defaults to ii or the last time", {
  st <- stiffness(mod_lin, events = ev(amt = 100, ii = 12, addl = 1), end = 24)
  expect_equal(attr(st, "horizon"), 12)
  expect_equal(st$index, st$lambda_max * 12)
  st <- stiffness(mod_lin, events = ev(amt = 100), end = 24)
  expect_equal(attr(st, "horizon"), 24)
  st <- stiffness(mod_lin, events = ev(amt = 100), end = 24, horizon = 2)
  expect_equal(attr(st, "horizon"), 2)
})

test_that("parameters come from the model", {
  st <- stiffness(param(mod_lin, KOUT = 20), events = ev(amt = 100), end = 4)
  expect_equal(st$lambda_max, rep(20, 5), tolerance = 1e-6)
})

test_that("simulated without random effects", {
  expect_silent(st <- stiffness(mod_mm, events = ev(amt = 100), end = 4))
  out <- as.data.frame(attr(st, "sim"))
  ref <- as.data.frame(mrgsim(zero_re(mod_mm), events = ev(amt = 100), end = 4))
  expect_equal(out$CENT, ref$CENT)
  # results don't depend on the random number state
  set.seed(11)
  a <- stiffness(mod_mm, events = ev(amt = 100), end = 4)
  set.seed(22)
  b <- stiffness(mod_mm, events = ev(amt = 100), end = 4)
  expect_identical(a, b)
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
  expect_false("ID" %in% c(names(st), names(st$eigen[[1]])))
})

test_that("solver statistics captured by the model are added", {
  st <- stiffness(mod_tmdd, events = ev(amt = 100, ii = 24, addl = 1),
                  end = 48, delta = 4)
  s <- st
  expect_true(all(c("nst", "meth", "lambda_est", "limiting_cmt", "work") %in%
                    names(s)))
  after <- s[s$time > 0, ]
  expect_true(all(after$meth == 2))
  expect_true(all(after$limiting_cmt %in% c("CENT", "TARGET", "COMPLEX")))
  expect_true(all(after$work >= 0))
})

test_that("defective Jacobian gives NA participation", {
  st <- stiffness(mod_defect, events = ev(amt = 100), end = 2)
  expect_equal(st$lambda_max, rep(0.5, 3), tolerance = 1e-6)
  expect_true(all(is.na(st$fast_cmt)))
  expect_equal(unlist(lapply(st$eigen, `[[`, "re")), rep(-0.5, 6), tolerance = 1e-6)
  expect_true(all(is.na(unlist(lapply(st$eigen, `[[`, "cmt")))))
  expect_true(all(is.na(unlist(lapply(st$eigen, `[[`, "p")))))
})

test_that("bad input is an error", {
  mod_pk <- mcode("stiffness-pk", "$PARAM CL=1, V=20\n$PKMODEL cmt = \"CENT\"")
  expect_error(stiffness(mod_pk), "advan 13")
})

test_that("stiffness() output is never rounded", {
  ref <- stiffness(mod_lin, events = ev(amt = 100), end = 4)
  st <- stiffness(update(mod_lin, digits = 2), events = ev(amt = 100), end = 4)
  expect_identical(attr(st, "sim"), attr(ref, "sim"))
  st <- stiffness(mod_lin, events = ev(amt = 100), end = 4, digits = 2)
  expect_identical(attr(st, "sim"), attr(ref, "sim"))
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
  expect_true("nst" %in% names(st))
  expect_false("solver_steps" %in% names(st))
})

test_that("parameters in events are set at each assessed record", {
  code <- '
$PARAM KA = 3, CL = 1, V = 10, COV = 10
$CMT GUT CENT
$MAIN double k = CL/V * COV/10;
$ODE
dxdt_GUT = -KA*GUT;
dxdt_CENT = KA*GUT - k*CENT;
'
  mod <- mcode("stiffness-events-param", code)
  mod <- update(mod, end = 240, delta = 24)
  e <- realize_addl(ev(amt = 100, ii = 24, addl = 9), as.ev = TRUE)
  e <- dplyr::mutate(e, COV = ifelse(time > 96, 100, 10))
  st <- stiffness(mod, events = e)
  # slowest rate is k = CL/V * COV/10: 0.1 for COV = 10, 1 for COV = 100
  expect_equal(st$lambda_min, ifelse(st$time > 96, 1, 0.1))
  expect_equal(st$lambda_max, rep(3, nrow(st)))
  # without the column, the model value is used throughout
  st0 <- stiffness(mod, events = dplyr::select(e, -COV))
  expect_equal(st0$lambda_min, rep(0.1, nrow(st0)))
  # a column in events that isn't a parameter is ignored
  e <- dplyr::mutate(e, other = 1)
  expect_equal(stiffness(mod, events = e)$lambda_min, st$lambda_min)
})

test_that("nocb determines which parameter values are used between doses", {
  code <- '
$PARAM KA = 3, CL = 1, V = 10, COV = 10
$CMT GUT CENT
$MAIN double k = CL/V * COV/10;
$ODE
dxdt_GUT = -KA*GUT;
dxdt_CENT = KA*GUT - k*CENT;
'
  mod <- mcode("stiffness-events-nocb", code)
  mod <- update(mod, end = 48, delta = 12)
  e <- dplyr::mutate(ev(amt = 100, time = c(0, 24, 48)), COV = c(10, 100, 1000))
  # lambda_min is min(k, KA) with k = 0.1 * COV / 10
  expect_equal(
    stiffness(mod, events = e)$lambda_min, 
    c(0.1, 1, 1, 3, 3)
  )
  expect_equal(
    stiffness(mod, events = e, nocb = FALSE)$lambda_min, 
    c(0.1, 0.1, 0.1, 1, 1)
  )
})
