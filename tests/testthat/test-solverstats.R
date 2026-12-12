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

test_that("solver stats do not carry over to the next individual", {
  data <- expand.ev(ID = 1:2, amt = 100)
  out <- mrgsim_df(mod_stiff, data, end = 24, delta = 12)
  id1 <- out[out$ID==1, names(out) != "ID"]
  id2 <- out[out$ID==2, names(out) != "ID"]
  rownames(id1) <- rownames(id2) <- NULL
  expect_equal(id2, id1)
  start <- out[out$time==0, ]
  expect_true(all(start$nst == 0))
  expect_true(all(start$meth == 0))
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

test_that("stiffness() runs models that call self.solver()", {
  st <- stiffness(mod_stiff, events = ev(amt = 100), end = 4, jacobian = TRUE)
  expect_equal(dim(st$jacobian[[1]]), c(3L, 3L))
})

code_plain <- '
$PARAM CL = 1, V = 20, KA = 1.2
$CMT GUT CENT
$ODE
dxdt_GUT = -KA*GUT;
dxdt_CENT = KA*GUT - (CL/V)*CENT;
$TABLE
capture CP = CENT/V;
'

solver_names <- c("solver_nst", "solver_nje", "solver_meth", "solver_lambda",
                  "solver_hlambda", "solver_lim", "solver_h", "solver_tsw")

test_that("mread(solverstats = TRUE) adds solver captures", {
  mod <- mcode("solverstats-plain", code_plain)
  mods <- mcode("solverstats-plain", code_plain, solverstats = TRUE)
  expect_equal(unname(mod@capture), "CP")
  expect_equal(unname(mods@capture), c(solver_names, "CP"))
  expect_true(mods@shlib$solverstats)
  expect_false(mod@shlib$solverstats)
  out <- mrgsim_df(mods, events = ev(amt = 100), end = 8)
  expect_true(all(solver_names %in% names(out)))
  expect_true(all(out$solver_meth[out$time > 0] == 1))
  # plain build is still usable after the solver build
  out0 <- mrgsim_df(mod, events = ev(amt = 100), end = 8)
  expect_equal(names(out0), c("ID", "time", "GUT", "CENT", "CP"))
  expect_equal(out0$CP, out$CP)
  expect_false(identical(soloc(mod), soloc(mods)))
  # outvars hides the solver columns
  out2 <- mrgsim_df(mods, events = ev(amt = 100), end = 8, outvars = "CP")
  expect_equal(names(out2), c("ID", "time", "CP"))
})

test_that("solverstats works for models without $TABLE", {
  code <- "$PARAM K = 1\n$CMT A\n$ODE dxdt_A = -K*A;"
  mod <- mcode("solverstats-notable", code, solverstats = TRUE)
  expect_equal(unname(mod@capture), solver_names)
  out <- mrgsim_df(mod, events = ev(amt = 1), end = 2)
  expect_true(all(out$solver_nst[out$time > 0] > 0))
})

test_that("solverstats is an error when the model uses reserved names", {
  code <- paste0(code_plain, "capture solver_nst = 1;\n")
  expect_error(
    mcode("solverstats-clash", code, solverstats = TRUE), 
    "reserved for solver statistics"
  )
})

test_that("mcode_cache keeps solver and plain builds apart", {
  soloc <- tempfile("solverstats-cache-")
  dir.create(soloc)
  m1 <- mcode_cache("solverstats-cache", code_plain, soloc = soloc)
  m2 <- mcode_cache("solverstats-cache", code_plain, soloc = soloc, solverstats = TRUE)
  m3 <- mcode_cache("solverstats-cache", code_plain, soloc = soloc)
  m4 <- mcode_cache("solverstats-cache", code_plain, soloc = soloc, solverstats = TRUE)
  expect_equal(unname(m1@capture), "CP")
  expect_equal(unname(m3@capture), "CP")
  expect_equal(unname(m2@capture), c(solver_names, "CP"))
  expect_equal(unname(m4@capture), c(solver_names, "CP"))
})

test_that("mread_cache rebuilds when the cached solver flag doesn't match", {
  soloc <- tempfile("solverstats-flag-")
  dir.create(soloc)
  m1 <- mcode_cache("solverstats-flag", code_plain, soloc = soloc, solverstats = TRUE)
  cache_file <- file.path(dirname(m1@shlib$source), "mrgmod_cache.RDS")
  expect_true(file.exists(cache_file))
  # plant a cached object without the flag in the solver build directory
  stale <- m1
  stale@shlib$solverstats <- NULL
  saveRDS(stale, cache_file)
  expect_message(
    m2 <- mcode_cache("solverstats-flag", code_plain, soloc = soloc, solverstats = TRUE),
    "Building"
  )
  expect_true(m2@shlib$solverstats)
  expect_message(
    mcode_cache("solverstats-flag", code_plain, soloc = soloc, solverstats = TRUE),
    "Loading model from cache"
  )
})

test_that("stiffness() picks up solver statistics from a solver build", {
  mod <- mcode("solverstats-stiff2", sub("\\$TABLE.*", "", code_stiff), solverstats = TRUE)
  st <- stiffness(mod, events = ev(amt = 100), end = 24, delta = 4)
  expect_true(all(c("nst", "nje", "meth", "lambda_est", "hlambda", 
                    "limiting_cmt", "h", "tsw", "work") %in% names(st)))
  expect_true(all(st$meth[st$time > 0] == 2))
})
