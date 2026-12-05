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

mod_tmdd <- mcode("advice-tmdd", code_tmdd)
mod_tmdds <- mcode("advice-tmdd", code_tmdd, solver = TRUE)
mod_pk <- mcode("advice-pk", code_pk, solver = TRUE)
dosing <- ev(amt = 100, ii = 24, addl = 6)

topics <- function(x, level = NULL) {
  if(!is.null(level)) x <- x[x$level == level, ]
  x$topic
}

test_that("result structure", {
  res <- solver_advice(stiffness(mod_tmdds, events = dosing, end = 168))
  expect_is(res, "mrgsolveradvice")
  expect_equal(names(res), c("findings", "tol_check", "tol_runs"))
  expect_null(res$tol_check)
  expect_null(res$tol_runs)
  adv <- res$findings
  expect_is(adv, "data.frame")
  expect_identical(as.data.frame(res), adv)
  expect_equal(names(adv), c("level", "topic", "finding", "suggestion"))
  expect_true(all(adv$level %in% c("warning", "note", "info")))
  # sorted by level
  lev <- match(adv$level, c("warning", "note", "info"))
  expect_false(is.unsorted(lev))
  expect_output(print(res), "Solver advice")
  expect_error(solver_advice(data.frame()), "result of stiffness")
})

test_that("stiffness and missing solver statistics are reported", {
  adv <- solver_advice(stiffness(mod_tmdd, events = dosing, end = 168))$findings
  expect_true(all(c("stiffness", "solver") %in% topics(adv, "info")))
  expect_match(adv$finding[adv$topic == "stiffness"], "is stiff")
  expect_false(any(c("maxsteps", "limiting") %in% adv$topic))
  adv <- solver_advice(stiffness(mod_pk, events = ev(amt = 100), end = 24))$findings
  expect_match(adv$finding[adv$topic == "stiffness"], "not stiff")
  expect_false("solver" %in% adv$topic)
})

test_that("maxsteps margin", {
  st <- stiffness(mod_tmdds, events = dosing, end = 168)
  expect_false("maxsteps" %in% solver_advice(st)$findings$topic)
  st <- stiffness(update(mod_tmdds, maxsteps = 250), events = dosing, end = 168)
  adv <- solver_advice(st)$findings
  expect_true("maxsteps" %in% topics(adv, "warning"))
  expect_match(adv$finding[adv$topic == "maxsteps"], "maxsteps of 1000 or more")
  expect_match(adv$suggestion[adv$topic == "maxsteps"], "update\\(\\) to increase maxsteps")
  # the limiting compartment becomes a note when work is flagged
  expect_true("limiting" %in% topics(adv, "note"))
  st <- stiffness(update(mod_tmdds, maxsteps = 1000), events = dosing, end = 168)
  expect_true("maxsteps" %in% topics(solver_advice(st)$findings, "note"))
})

test_that("compartments where atol dominates", {
  st <- stiffness(mod_pk, events = ev(amt = 100), end = 24)
  expect_false("atol" %in% solver_advice(st)$findings$topic)
  st <- stiffness(mod_pk, events = ev(amt = 1e-6), end = 24)
  adv <- solver_advice(st)$findings
  at <- adv[adv$topic == "atol", ]
  expect_equal(nrow(at), 2)
  expect_match(at$finding[1], "^GUT")
  expect_match(at$finding[2], "^CENT")
  expect_match(at$finding[2], "an atol around 6e-10")
  expect_match(at$suggestion[2], "custom_atol\\(\\)")
  # no advice to loosen a tolerance it says to tighten
  lim <- adv[adv$topic == "limiting", ]
  expect_match(lim$suggestion, "See the atol finding for CENT")
  # custom tolerances are used
  tight <- custom_tol(mod_pk, .atol = list(GUT = 1e-14, CENT = 1e-14))
  st <- stiffness(tight, events = ev(amt = 1e-6), end = 24)
  expect_false("atol" %in% solver_advice(st)$findings$topic)
})

test_that("growing processes are a warning", {
  mod <- mcode("advice-grow", "$PARAM K = 0.1\n$CMT A\n$ODE dxdt_A = K*A;",
               solver = TRUE)
  adv <- solver_advice(stiffness(mod, events = ev(amt = 1), end = 10))$findings
  expect_true("growth" %in% topics(adv, "warning"))
  # single compartment: no limiting finding
  expect_false("limiting" %in% adv$topic)
})

tighter <- function(adv) adv[adv$topic == "tolerance" & grepl("tighter", adv$finding), ]
looser <- function(adv) adv[adv$topic == "tolerance" & grepl("looser", adv$finding), ]

test_that("tol_check compares with tighter and looser tolerances", {
  st <- stiffness(mod_tmdds, events = dosing, end = 168)
  res <- solver_advice(st)
  expect_false("tolerance" %in% res$findings$topic)
  expect_null(res$tol_check)
  expect_null(res$tol_runs)
  res <- solver_advice(st, tol_check = TRUE)
  adv <- res$findings
  expect_equal(sum(adv$topic == "tolerance"), 2)
  expect_equal(tighter(adv)$level, "info")
  expect_match(tighter(adv)$finding, "10x tighter.*solver steps go from")
  expect_true(is.na(tighter(adv)$suggestion))
  # looser: outputs barely change and fewer steps, so loosening is suggested
  expect_equal(looser(adv)$level, "info")
  expect_match(looser(adv)$suggestion, "loosen them")
  runs <- res$tol_runs
  expect_equal(runs$mult, c(0.1, 1, 10))
  expect_true(all(runs$steps > 0))
  expect_true(runs$steps[1] > runs$steps[2] && runs$steps[2] > runs$steps[3])
  expect_true(is.na(runs$rel_diff[2]))
  expect_true(all(is.na(runs$error)))
  tab <- res$tol_check
  expect_equal(
    names(tab), 
    c("mult", "output", "max_diff", "scale", "rel_diff", "ID", "time")
  )
  expect_equal(sort(unique(tab$mult)), c(0.1, 10))
  expect_setequal(tab$output[tab$mult == 0.1], c("CENT", "TARGET", "COMPLEX"))
  expect_true(all(tab$rel_diff < 1e-3))
  expect_output(print(res), "x\\$tol_runs")
})

test_that("tol_check flags tolerances that aren't adequate", {
  st <- stiffness(mod_pk, events = ev(amt = 1e-6), end = 24)
  adv <- solver_advice(st, tol_check = TRUE)$findings
  tol <- tighter(adv)
  expect_true(tol$level %in% c("note", "warning"))
  expect_match(tol$suggestion, "update\\(\\)")
  expect_match(tol$suggestion, "custom_rtol\\(\\) and custom_atol\\(\\)")
  # looser tolerances change the outputs, so no suggestion to loosen
  expect_true(is.na(looser(adv)$suggestion))
})

test_that("tol_mult takes any set of multipliers", {
  st <- stiffness(mod_pk, events = ev(amt = 100), end = 24)
  res <- solver_advice(st, tol_check = TRUE, tol_mult = c(100, 0.01, 1, 0.1))
  expect_equal(res$tol_runs$mult, c(0.01, 0.1, 1, 100))
  expect_equal(sum(res$findings$topic == "tolerance"), 3)
  res <- solver_advice(st, tol_check = TRUE, tol_mult = 0.1)
  expect_equal(res$tol_runs$mult, c(0.1, 1))
  expect_equal(nrow(looser(res$findings)), 0)
})

test_that("tol_check is deterministic for models with random effects", {
  code <- paste0(code_pk, '
  $OMEGA 0.1
  $MAIN double KAi = KA * exp(ETA(1));
  ')
  code <- sub("dxdt_GUT = -KA\\*GUT;", "dxdt_GUT = -KAi*GUT;", code)
  code <- sub("KA\\*GUT - ", "KAi*GUT - ", code)
  mod <- mcode("advice-re", code, solver = TRUE)
  st <- stiffness(mod, events = ev(amt = 100), nid = 5, end = 24)
  res <- solver_advice(st, tol_check = TRUE)
  expect_true(all(res$tol_check$rel_diff[res$tol_check$mult == 0.1] < 1e-5))
  runif(10)
  res2 <- solver_advice(st, tol_check = TRUE)
  expect_identical(res$tol_check, res2$tol_check)
  expect_identical(res$tol_runs, res2$tol_runs)
})

test_that("tol_check reports when a simulation fails", {
  st <- stiffness(update(mod_tmdds, maxsteps = 160), events = dosing, end = 168)
  res <- suppressMessages(solver_advice(st, tol_check = TRUE))
  tol <- tighter(res$findings)
  expect_equal(tol$level, "warning")
  expect_match(tol$finding, "10x tighter failed")
  expect_false(is.na(res$tol_runs$error[res$tol_runs$mult == 0.1]))
  # the looser run still worked
  expect_true(is.na(res$tol_runs$error[res$tol_runs$mult == 10]))
  expect_equal(unique(res$tol_check$mult), 10)
})

test_that("tol_mult must be positive numbers", {
  st <- stiffness(mod_pk, events = ev(amt = 100), end = 4)
  expect_error(solver_advice(st, tol_check = TRUE, tol_mult = -1), "tol_mult")
  expect_error(solver_advice(st, tol_check = TRUE, tol_mult = "a"), "tol_mult")
  expect_error(solver_advice(st, tol_check = TRUE, tol_mult = 1), "other than 1")
  expect_error(solver_advice(st, tol_check = TRUE, tol_factor = 10), "unused")
})

test_that("suggestions point to functions rather than giving code", {
  st <- stiffness(update(mod_tmdds, maxsteps = 250), events = dosing, end = 168)
  adv1 <- solver_advice(st, tol_check = TRUE)
  st <- stiffness(mod_pk, events = ev(amt = 1e-6), end = 24)
  adv2 <- solver_advice(st, tol_check = TRUE)
  adv3 <- solver_advice(stiffness(mod_tmdd, events = dosing, end = 168))
  sug <- c(adv1$findings$suggestion, adv2$findings$suggestion,
           adv3$findings$suggestion)
  sug <- sug[!is.na(sug)]
  expect_false(any(grepl("<-", sug, fixed = TRUE)))
  expect_false(any(grepl("mod,", sug, fixed = TRUE)))
})
