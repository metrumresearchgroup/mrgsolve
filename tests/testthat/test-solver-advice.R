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

context("test-solver-advice")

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
'

code_pk <- '
$PARAM CL = 1, V = 20, KA = 1.2
$CMT GUT CENT
$ODE
dxdt_GUT = -KA*GUT;
dxdt_CENT = KA*GUT - (CL/V)*CENT;
'

mod_tmdds <- mcode("advice-tmdd", code_tmdd, solver = TRUE)
mod_pk <- mcode("advice-pk", code_pk, solver = TRUE)
dosing <- ev(amt = 100, ii = 24, addl = 6)

test_that("tol_check summarizes runs at tighter and looser tolerances", {
  res <- tol_check(mod_tmdds, events = dosing, end = 168)
  expect_is(res, "mrgtolcheck")
  expect_equal(names(res), c("summary", "outputs"))
  expect_is(res$summary, "tbl_df")
  expect_is(res$outputs, "tbl_df")
  expect_identical(as.data.frame(res), as.data.frame(res$summary))
  runs <- res$summary
  expect_equal(runs$mult, c(0.1, 1, 10))
  expect_true(all(runs$steps > 0))
  expect_true(runs$steps[1] > runs$steps[2] && runs$steps[2] > runs$steps[3])
  expect_true(is.na(runs$rel_diff[runs$mult == 1]))
  expect_true(all(is.na(runs$error)))
  tab <- res$outputs
  expect_equal(
    names(tab), 
    c("mult", "logTol", "output", "max_diff", "scale", "rel_diff", "time")
  )
  expect_setequal(tab$output[tab$mult == 0.1], c("CENT", "TARGET", "COMPLEX"))
  expect_true(all(tab$rel_diff < 1e-3))
  expect_output(print(res), "logTol")
  expect_identical(capture.output(print(res)), capture.output(print(res$summary)))
})

test_that("vary chooses which tolerance to change", {
  args <- list(mod_pk, events = ev(amt = 1e-6), end = 24)
  # rtol by default
  res <- do.call(tol_check, args)
  expect_equal(res$summary$mult, c(0.1, 1, 10))
  # logTol is log10 of the tolerance used on each run
  expect_equal(res$summary$logTol, log10(mod_pk@rtol * c(0.1, 1, 10)))
  expect_equal(unique(res$outputs$logTol), log10(mod_pk@rtol * c(0.1, 10)))
  res <- do.call(tol_check, c(args, vary = "atol", mult = 100))
  expect_equal(res$summary$logTol, log10(mod_pk@atol * c(1, 100)))
  res <- do.call(tol_check, c(args, vary = "both", mult = 0.1))
  expect_equal(res$summary$mult, c(0.1, 1))
  expect_true(all(is.na(res$summary$logTol)))
  expect_error(do.call(tol_check, c(args, vary = "foo")), "vary")
  expect_error(do.call(tol_check, c(args, vary = 1)), "vary")
  expect_error(do.call(tol_check, c(args, list(vary = c("rtol", "atol")))), "vary")
})

test_that("tol_check shows which tolerance isn't adequate", {
  # tiny amounts: atol matters, rtol doesn't
  rel <- function(vary) {
    res <- tol_check(mod_pk, events = ev(amt = 1e-6), end = 24, vary = vary, 
                     mult = 0.1)
    res$summary$rel_diff[res$summary$mult == 0.1]
  }
  expect_gt(rel("atol"), 10 * rel("rtol"))
})

test_that("mult takes any set of multipliers", {
  res <- tol_check(mod_pk, events = ev(amt = 100), end = 24, mult = c(100, 0.01, 1, 0.1), 
                       vary = "rtol")
  expect_equal(res$summary$mult, c(0.01, 0.1, 1, 100))
  res <- tol_check(mod_pk, events = ev(amt = 100), end = 24, mult = 0.1)
  expect_equal(res$summary$mult, c(0.1, 1))
})

test_that("tol_check is deterministic for models with random effects", {
  code <- paste0(code_pk, '
  $OMEGA 0.1
  $MAIN double KAi = KA * exp(ETA(1));
  ')
  code <- sub("dxdt_GUT = -KA\\*GUT;", "dxdt_GUT = -KAi*GUT;", code)
  code <- sub("KA\\*GUT - ", "KAi*GUT - ", code)
  mod <- mcode("advice-re", code, solver = TRUE)
  res <- tol_check(mod, events = ev(amt = 100), end = 24)
  expect_true(all(res$outputs$rel_diff[res$outputs$mult == 0.1] < 1e-5))
  runif(10)
  res2 <- tol_check(mod, events = ev(amt = 100), end = 24)
  expect_identical(res$outputs, res2$outputs)
  expect_identical(res$summary, res2$summary)
})

test_that("tol_check reports when a simulation fails", {
  res <- suppressMessages(tol_check(update(mod_tmdds, maxsteps = 160), events = dosing, end = 168, vary = "both"))
  runs <- res$summary
  expect_false(is.na(runs$error[runs$mult == 0.1]))
  # the looser run still worked
  expect_true(is.na(runs$error[runs$mult == 10]))
  expect_equal(unique(res$outputs$mult), 10)
})

test_that("mult must be positive numbers", {
  expect_error(tol_check(mod_pk, events = ev(amt = 100), end = 4, mult = -1), "mult")
  expect_error(tol_check(mod_pk, events = ev(amt = 100), end = 4, mult = "a"), "mult")
  expect_error(tol_check(mod_pk, events = ev(amt = 100), end = 4, mult = 1), "other than 1")
})

test_that("tol_check() needs a model", {
  expect_error(tol_check(data.frame()), "must be a model object")
})

test_that("tol_check() on a model", {
  b <- tol_check(mod_tmdds, events = dosing, end = 168, delta = 2, 
                 add = 100.5)
  expect_is(b, "mrgtolcheck")
  expect_true(all(b$summary$steps > 0))
  # random effects are zero, as in stiffness()
  code <- paste0(code_pk, '$OMEGA 1\n$MAIN double KAi = KA * exp(ETA(1));')
  mod <- mcode("advice-re-model", code)
  set.seed(1)
  x <- tol_check(mod, events = ev(amt = 100), end = 24)
  set.seed(2)
  y <- tol_check(mod, events = ev(amt = 100), end = 24)
  expect_identical(x, y)
})

test_that("tol_check() on a model takes the same inputs as stiffness()", {
  expect_warning(tol_check(mod_pk, events = ev(amt = 1), nid = 2), "nid")
  expect_error(tol_check(mod_pk, events = ev(amt = 1, ID = 1:2)), 
               "more than one ID")
  expect_error(tol_check(mod_pk, events = data.frame(amt = 1)), "event object")
})
