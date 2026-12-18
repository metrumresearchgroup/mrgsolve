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

# What the auto solver did, from the verbose report
auto_report <- function(mod, ...) {
  out <- NULL
  txt <- capture.output(out <- mrgsim(update(mod, solver = "auto", verbose = TRUE), ...))
  line <- grep("solver = auto", txt, value = TRUE)
  num <- function(what) as.numeric(sub(paste0(".*", what, ": ([0-9]+).*"), "\\1", line))
  list(
    out = out,
    tsit5 = num("tsit5 steps"), rodas5p = num("rodas5p steps"),
    switches = num("switches"), failovers = num("failovers"),
    ended = sub(".*ended on: ", "", line)
  )
}

mod_pkpd <- mcode("auto-pkpd", '
$PARAM CL = 1.1, V = 20, KA = 1.3, KIN = 10, KOUT = 2, IC50 = 2
$CMT GUT CENT RESP
$MAIN RESP_0 = KIN / KOUT;
$ODE
double CP = CENT / V;
dxdt_GUT = -KA * GUT;
dxdt_CENT = KA * GUT - (CL / V) * CENT;
dxdt_RESP = KIN * (1 - CP / (IC50 + CP)) - KOUT * RESP;
', quiet = TRUE)

mod_tmdd <- mcode("auto-tmdd", '
$PARAM KEL = 0.1, KON = 10, KOFF = 1, KINT = 0.1, KSYN = 1, KDEG = 0.1
$CMT L R C
$MAIN R_0 = KSYN / KDEG;
$ODE
double bind = KON * L * R;
dxdt_L = -KEL * L - bind + KOFF * C;
dxdt_R = KSYN - KDEG * R - bind + KOFF * C;
dxdt_C = bind - KOFF * C - KINT * C;
', quiet = TRUE)

test_that("auto can be selected and validated", {
  mod <- update(mod_pkpd, solver = "auto")
  expect_identical(mod@solver, "auto")
  expect_match(capture.output(show(mod)), "solver: auto", all = FALSE)
  expect_error(update(mod_pkpd, solver = "automatic"), "solver must be")
})

test_that("auto stays with tsit5 on a non-stiff model", {
  e <- ev(amt = 100, ii = 12, addl = 13)
  r <- auto_report(mod_pkpd, events = e, nid = 5, end = 168, delta = 0.5)
  expect_equal(r$rodas5p, 0)
  expect_equal(r$switches, 0)
  expect_identical(r$ended, "tsit5")
  ref <- mrgsim(update(mod_pkpd, rtol = 1e-10, atol = 1e-10), events = e, 
                nid = 5, end = 168, delta = 0.5, output = "df")
  expect_lt(max_rel_diff(r$out, ref, c("GUT", "CENT", "RESP")), 1e-5)
})

test_that("auto moves to rodas5p on a stiff model with frequent dosing", {
  e <- ev(amt = 100, ii = 1, addl = 71)
  r <- auto_report(mod_tmdd, events = e, nid = 10, end = 72, delta = 0.25)
  expect_identical(r$ended, "rodas5p")
  expect_gt(r$rodas5p, 0)
  expect_gte(r$switches, 1)
  ref <- mrgsim(update(mod_tmdd, rtol = 1e-10, atol = 1e-10), events = e, 
                nid = 10, end = 72, delta = 0.25, output = "df")
  expect_lt(max_rel_diff(r$out, ref, c("L", "R", "C")), 1e-4)
})

test_that("auto hands an interval to the other solver when one fails", {
  # No dosing and long intervals of stiff dynamics: tsit5 runs out of steps 
  # in the first call and rodas5p takes over
  r <- auto_report(
    mod_tmdd, init = list(L = 100), end = 200, delta = 100, nid = 1
  )
  expect_gte(r$failovers, 1)
  expect_identical(r$ended, "rodas5p")
  ref <- mrgsim(update(mod_tmdd, rtol = 1e-10, atol = 1e-10), 
                init = list(L = 100), end = 200, delta = 100, output = "df")
  expect_lt(max_rel_diff(r$out, ref, c("L", "R", "C")), 1e-5)
})

test_that("auto agrees with lsoda on dosing scenarios", {
  mod <- param(devtran_scenario_model(), MT = 1e6)
  mod <- update(mod, rtol = 1e-9, atol = 1e-9)
  moda <- update(mod, solver = "auto")
  for(sc in names(devtran_scenarios())) {
    scenario <- devtran_scenarios()[[sc]]
    a <- devtran_scenario_run(mod, scenario)
    b <- devtran_scenario_run(moda, scenario)
    expect_identical(dim(a), dim(b))
    expect_identical(a[, "time"], b[, "time"], info = sc)
    expect_lt(max_rel_diff(b, a, c("GUT", "CENT")), 1e-6)
  }
})

test_that("auto handles many ids and idata", {
  idata <- data.frame(ID = 1:8, KON = c(0.1, 1, 5, 10, 20, 50, 100, 200))
  e <- ev(amt = 100, ii = 4, addl = 11)
  args <- list(events = e, idata = idata, end = 48, delta = 0.5, output = "df")
  a <- do.call(mrgsim, c(list(update(mod_tmdd, rtol = 1e-8, atol = 1e-8)), args))
  b <- do.call(mrgsim, c(list(update(mod_tmdd, rtol = 1e-8, atol = 1e-8, solver = "auto")), args))
  expect_identical(a$ID, b$ID)
  expect_lt(max_rel_diff(b, a, c("L", "R", "C")), 1e-5)
})

test_that("auto falls back to lsoda when neither solver can proceed", {
  bad <- mcode("auto-nan", '
  $CMT A
  $ODE
  dxdt_A = log(-1.0 * (1 + A));
  ', quiet = TRUE)
  # Returns what lsoda returns for this model rather than hanging or failing
  # on its own
  a <- quiet_try(mrgsim(bad, init = list(A = 1), output = "df"))
  b <- quiet_try(mrgsim(update(bad, solver = "auto"), init = list(A = 1), 
                        output = "df"))
  expect_equal(b$result, a$result)
})
