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
  expect_equal(names(res), "findings")
  adv <- res$findings
  expect_is(adv, "tbl_df")
  expect_identical(as.data.frame(res), as.data.frame(adv))
  expect_false(inherits(as.data.frame(res), "tbl_df"))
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

# tolerance findings for one tolerance ("rtol", "atol", or "rtol and atol")
tighter <- function(adv, tol) {
  adv[adv$topic == "tolerance" & 
        grepl(paste0("with ", tol, " [0-9.]+x tighter"), adv$finding), ]
}
looser <- function(adv, tol) {
  adv[adv$topic == "tolerance" & 
        grepl(paste0("with ", tol, " [0-9.]+x looser"), adv$finding), ]
}

test_that("tol_check varies rtol and atol separately", {
  st <- stiffness(mod_tmdds, events = dosing, end = 168)
  expect_false("tolerance" %in% solver_advice(st)$findings$topic)
  res <- tol_check(st, vary = c("rtol", "atol"))
  expect_is(res, "mrgtolcheck")
  expect_equal(names(res), c("findings", "summary", "outputs"))
  expect_is(res$findings, "tbl_df")
  expect_is(res$summary, "tbl_df")
  expect_is(res$outputs, "tbl_df")
  expect_identical(as.data.frame(res), as.data.frame(res$findings))
  expect_true(all(res$findings$topic == "tolerance"))
  adv <- res$findings
  expect_equal(sum(adv$topic == "tolerance"), 4)
  for(tol in c("rtol", "atol")) {
    expect_equal(tighter(adv, tol)$level, "info")
    expect_match(tighter(adv, tol)$finding, "10x tighter.*solver steps go from")
    expect_true(is.na(tighter(adv, tol)$suggestion))
    expect_equal(looser(adv, tol)$level, "info")
  }
  # a looser atol saves enough steps to suggest it; a looser rtol doesn't
  expect_match(looser(adv, "atol")$suggestion, "custom_atol\\(\\)\\) to loosen it")
  expect_true(is.na(looser(adv, "rtol")$suggestion))
  runs <- res$summary
  expect_equal(runs$vary, c("rtol", "atol", "none", "rtol", "atol"))
  expect_equal(runs$mult, c(0.1, 0.1, 1, 10, 10))
  expect_equal(
    runs$tolerance, 
    c("10x tighter", "10x tighter", "current", "10x  looser", "10x  looser")
  )
  expect_true(all(runs$steps > 0))
  base <- runs$steps[runs$vary == "none"]
  for(tol in c("rtol", "atol")) {
    st_tol <- runs$steps[runs$vary == tol]
    expect_true(st_tol[1] > base && base > st_tol[2])
  }
  expect_true(is.na(runs$rel_diff[runs$vary == "none"]))
  expect_true(all(is.na(runs$error)))
  tab <- res$outputs
  expect_equal(
    names(tab), 
    c("vary", "mult", "tolerance", "logTol", "output", "max_diff", "scale", 
      "rel_diff", 
      "time")
  )
  expect_equal(unique(tab$vary), c("rtol", "atol"))
  expect_setequal(
    tab$output[tab$vary == "rtol" & tab$mult == 0.1], 
    c("CENT", "TARGET", "COMPLEX")
  )
  expect_true(all(tab$rel_diff < 1e-3))
  expect_output(print(res), "x\\$summary")
  expect_output(print(res), "Tolerance check")
})

test_that("vary chooses which tolerances to check", {
  st <- stiffness(mod_pk, events = ev(amt = 1e-6), end = 24)
  # rtol only by default
  res <- tol_check(st)
  expect_equal(res$summary$vary, c("rtol", "none", "rtol"))
  expect_equal(res$summary$mult, c(0.1, 1, 10))
  expect_equal(nrow(res$findings), 2)
  # logTol is log10 of the tolerance used on each run
  expect_equal(res$summary$logTol, log10(mod_pk@rtol * c(0.1, 1, 10)))
  expect_equal(unique(res$outputs$logTol), log10(mod_pk@rtol * c(0.1, 10)))
  res <- tol_check(st, vary = "atol", mult = 100)
  expect_equal(res$summary$logTol, log10(mod_pk@atol * c(1, 100)))
  res <- tol_check(st, vary = c("rtol", "atol", "both"), mult = 0.1)
  lt <- res$summary$logTol
  expect_equal(lt[res$summary$vary == "rtol"], log10(mod_pk@rtol * 0.1))
  expect_equal(lt[res$summary$vary == "atol"], log10(mod_pk@atol * 0.1))
  expect_true(is.na(lt[res$summary$vary == "both"]))
  expect_true(is.na(lt[res$summary$vary == "none"]))
  res <- tol_check(st, vary = "both", mult = 0.1)
  expect_equal(res$summary$vary, c("both", "none"))
  expect_match(tighter(res$findings, "rtol and atol")$suggestion, 
               "custom_rtol\\(\\) and custom_atol\\(\\)")
  res <- tol_check(st, vary = c("atol", "rtol", "both", "atol"))
  expect_equal(unique(res$summary$vary), c("atol", "rtol", "both", "none"))
  expect_error(tol_check(st, vary = "foo"), "vary")
  expect_error(tol_check(st, vary = 1), "vary")
})

test_that("tol_check shows which tolerance isn't adequate", {
  # tiny amounts: atol matters, rtol doesn't
  st <- stiffness(mod_pk, events = ev(amt = 1e-6), end = 24)
  res <- tol_check(st, vary = c("rtol", "atol"))
  adv <- res$findings
  ta <- tighter(adv, "atol")
  expect_true(ta$level %in% c("note", "warning"))
  expect_match(ta$suggestion, "tighten atol.*custom_atol\\(\\)")
  expect_equal(tighter(adv, "rtol")$level, "info")
  runs <- res$summary
  expect_gt(
    runs$rel_diff[runs$vary == "atol" & runs$mult == 0.1], 
    10 * runs$rel_diff[runs$vary == "rtol" & runs$mult == 0.1]
  )
  # looser tolerances change the outputs, so no suggestion to loosen
  expect_true(is.na(looser(adv, "atol")$suggestion))
})

test_that("mult takes any set of multipliers", {
  st <- stiffness(mod_pk, events = ev(amt = 100), end = 24)
  res <- tol_check(st, mult = c(100, 0.01, 1, 0.1), 
                       vary = "rtol")
  expect_equal(res$summary$mult, c(0.01, 0.1, 1, 100))
  expect_equal(
    res$summary$tolerance, 
    c("100x tighter", "10x tighter", "current", "100x  looser")
  )
  expect_equal(sum(res$findings$topic == "tolerance"), 3)
  res <- tol_check(st, mult = 0.1)
  expect_equal(res$summary$mult, c(0.1, 1))
  expect_equal(nrow(looser(res$findings, "rtol")), 0)
})

test_that("tol_check is deterministic for models with random effects", {
  code <- paste0(code_pk, '
  $OMEGA 0.1
  $MAIN double KAi = KA * exp(ETA(1));
  ')
  code <- sub("dxdt_GUT = -KA\\*GUT;", "dxdt_GUT = -KAi*GUT;", code)
  code <- sub("KA\\*GUT - ", "KAi*GUT - ", code)
  mod <- mcode("advice-re", code, solver = TRUE)
  st <- stiffness(mod, events = ev(amt = 100), end = 24)
  res <- tol_check(st)
  expect_true(all(res$outputs$rel_diff[res$outputs$mult == 0.1] < 1e-5))
  runif(10)
  res2 <- tol_check(st)
  expect_identical(res$outputs, res2$outputs)
  expect_identical(res$summary, res2$summary)
})

test_that("the stiffness() simulation is the tol_check baseline", {
  # tol_check() compares against x$sim instead of simulating it again
  code <- paste0(code_pk, '$OMEGA 0.1\n$CAPTURE CL')
  mod <- mcode("advice-base", code, solver = TRUE)
  st <- stiffness(mod, events = dosing, end = 168, add = 100.5)
  again <- do.call(mrgsim, c(list(st$sim@mod), st$args))
  expect_identical(as.data.frame(again), as.data.frame(st$sim))
})

test_that("tol_check reports when a simulation fails", {
  st <- stiffness(update(mod_tmdds, maxsteps = 160), events = dosing, end = 168)
  res <- suppressMessages(tol_check(st, vary = "both"))
  tol <- tighter(res$findings, "rtol and atol")
  expect_equal(tol$level, "warning")
  expect_match(tol$finding, "rtol and atol 10x tighter failed")
  runs <- res$summary
  expect_false(is.na(runs$error[runs$mult == 0.1]))
  # the looser run still worked
  expect_true(is.na(runs$error[runs$mult == 10]))
  expect_equal(unique(res$outputs$mult), 10)
})

test_that("mult must be positive numbers", {
  st <- stiffness(mod_pk, events = ev(amt = 100), end = 4)
  expect_error(tol_check(st, mult = -1), "mult")
  expect_error(tol_check(st, mult = "a"), "mult")
  expect_error(tol_check(st, mult = 1), "other than 1")
})

test_that("suggestions point to functions rather than giving code", {
  st <- stiffness(update(mod_tmdds, maxsteps = 250), events = dosing, end = 168)
  adv1 <- solver_advice(st, tol = tol_check(st))
  st <- stiffness(mod_pk, events = ev(amt = 1e-6), end = 24)
  adv2 <- solver_advice(st, tol = tol_check(st))
  adv3 <- solver_advice(stiffness(mod_tmdd, events = dosing, end = 168))
  sug <- c(adv1$findings$suggestion, adv2$findings$suggestion,
           adv3$findings$suggestion)
  sug <- sug[!is.na(sug)]
  expect_false(any(grepl("<-", sug, fixed = TRUE)))
  expect_false(any(grepl("mod,", sug, fixed = TRUE)))
})

test_that("tolerance multipliers have readable labels", {
  expect_equal(
    mrgsolve:::describe_mult(c(0.01, 0.1, 0.5, 1, 1.5, 10, 1000)),
    c("100x tighter", "10x tighter", "2x tighter", "current", "1.5x  looser",
      "10x  looser", "1000x  looser")
  )
})

test_that("tol_check() findings can be added to solver_advice()", {
  st <- stiffness(mod_pk, events = ev(amt = 1e-6), end = 24)
  tc <- tol_check(st)
  adv <- solver_advice(st)$findings
  both <- solver_advice(st, tol = tc)$findings
  expect_equal(nrow(both), nrow(adv) + nrow(tc$findings))
  expect_setequal(both$finding, c(adv$finding, tc$findings$finding))
  lev <- match(both$level, c("warning", "note", "info"))
  expect_false(is.unsorted(lev))
  expect_error(solver_advice(st, tol = data.frame()), "result of tol_check")
  expect_error(solver_advice(st, tol = "yes"), "result of tol_check")
  # TRUE runs tol_check() with its defaults; FALSE and NULL skip it
  expect_identical(solver_advice(st, tol = TRUE), solver_advice(st, tol = tc))
  expect_identical(solver_advice(st, tol = FALSE), solver_advice(st))
  expect_identical(solver_advice(st, tol = NULL), solver_advice(st))
  expect_error(tol_check(data.frame()), "result of stiffness\\(\\) or a model")
})

test_that("tol_check() on a model matches tol_check() on stiffness()", {
  st <- stiffness(mod_tmdds, events = dosing, end = 168, delta = 2, 
                  add = 100.5)
  a <- tol_check(st, vary = c("rtol", "atol"))
  b <- tol_check(mod_tmdds, events = dosing, end = 168, delta = 2, 
                 add = 100.5, vary = c("rtol", "atol"))
  expect_is(b, "mrgtolcheck")
  expect_identical(b, a)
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
  expect_error(tol_check(mod_pk, events = ev(amt = 1), nid = 2), 
               "tol_check\\(\\) simulates a single individual")
  expect_error(tol_check(mod_pk, idata = data.frame(ID = 1:2)), 
               "`idata` can't be used")
  expect_error(tol_check(mod_pk, events = ev(amt = 1, ID = 1:2)), 
               "more than one ID")
  expect_error(tol_check(mod_pk, digits = 3), "digits")
  expect_error(tol_check(mod_pk, events = data.frame(amt = 1)), "event object")
  st <- stiffness(mod_pk, events = ev(amt = 100), end = 24)
  expect_error(tol_check(st, end = 48), "only `mult` and `vary`")
})
