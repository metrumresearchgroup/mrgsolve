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

mod_house <- update(zero_re(house()), rtol = 1e-9, atol = 1e-9)
cols_house <- c("GUT", "CENT", "RESP")

# Compare tsit and vern to lsoda on the house model for one dosing scenario 
# at each recsort
expect_matches_lsoda <- function(..., obsaug = FALSE) {
  mod <- update(zero_re(house()), rtol = 1e-9, atol = 1e-9)
  cols <- c("GUT", "CENT", "RESP")
  for(recsort in 1:4) {
    args <- list(..., recsort = recsort, obsaug = obsaug, end = 48, delta = 0.5)
    info <- paste("recsort", recsort)
    a <- do.call(mrgsim_df, c(list(mod), args))
    
    b <- do.call(mrgsim_df, c(list(mod, solver = "tsit"), args))
    expect_identical(dim(a), dim(b), info = info)
    expect_identical(a$time, b$time, info = info)
    expect_lt(max_rel_diff(b, a, cols), 1e-6)
    
    b <- do.call(mrgsim_df, c(list(mod, solver = "vern"), args))
    expect_identical(dim(a), dim(b), info = info)
    expect_identical(a$time, b$time, info = info)
    expect_lt(max_rel_diff(b, a, cols), 1e-6)
  }
}

test_that("solvers agree with lsoda: bolus", {
  expect_matches_lsoda(events = ev(amt = 100, cmt = 1, ii = 12, addl = 3))
})

test_that("solvers agree with lsoda: infusion", {
  expect_matches_lsoda(
    events = ev(amt = 100, cmt = 2, rate = 50, ii = 12, addl = 3)
  )
})

test_that("solvers agree with lsoda: reset", {
  data <- data.frame(
    ID = c(1, 1, 2, 2), 
    time = c(0, 30, 0, 30), 
    evid = c(1, 3, 1, 3),
    cmt = 1, 
    amt = c(100, 0, 200, 0), 
    ii = c(12, 0, 12, 0), 
    addl = c(1, 0, 1, 0)
  )
  expect_matches_lsoda(data = data, obsaug = TRUE)
})

test_that("solvers agree with lsoda: reset and dose", {
  data <- data.frame(
    ID = c(1, 1, 2, 2), 
    time = c(0, 30, 0, 30), 
    evid = c(1, 4, 1, 4),
    cmt = 1, 
    amt = c(100, 50, 200, 100), 
    rate = c(0, 0, 0, 25),
    ii = c(12, 0, 12, 0), 
    addl = c(1, 0, 1, 0)
  )
  expect_matches_lsoda(data = data, obsaug = TRUE)
})

test_that("solvers agree with lsoda: steady state", {
  expect_matches_lsoda(
    events = ev(amt = 100, cmt = 1, ii = 12, addl = 2, ss = 1, time = 6)
  )
})

test_that("solvers handle many ids, idata and tiny intervals", {
  idata <- expand.idata(CL = seq(0.5, 3, length.out = 6))
  
  e <- ev(amt = 100, ii = 12, addl = 5)
  
  mod <- update(mod_house, end = 72, delta = 0.25, rtol = 1e-9, atol = 1e-9)
  
  a <- mrgsim_df(mod, events = e, idata = idata)
  
  b <- mrgsim_df(mod, events = e, idata = idata, solver = "tsit")
  expect_identical(a$ID, b$ID)
  expect_lt(max_rel_diff(b, a, cols_house), 1e-6)
  
  # No state leaks from one individual to the next
  one <- mrgsim_df(mod, events = e, idata = idata[4, ], solver = "tsit")
  expect_equal(one$CENT, b$CENT[b$ID == 4])
  
  b <- mrgsim_df(mod, events = e, idata = idata, solver = "vern")
  expect_identical(a$ID, b$ID)
  expect_lt(max_rel_diff(b, a, cols_house), 1e-6)
  one <- mrgsim_df(mod, events = e, idata = idata[4, ], solver = "vern")
  expect_equal(one$CENT, b$CENT[b$ID == 4])
})

test_that("solvers follow time-varying covariates", {
  # WT affects CL and VC in the house model
  mod <- update(zero_re(house()), rtol = 1e-9, atol = 1e-9)
  data <- data.frame(
    ID = 1, 
    time = c(0, 0, 3, 7, 11, 20, 30), 
    evid = c(1, 0, 0, 0, 0, 1, 0), 
    amt = c(100, 0, 0, 0, 0, 100, 0),
    cmt = 1, 
    WT = c(70, 70, 55, 55, 90, 90, 40)
  )
  for(nocb in c(TRUE, FALSE)) {
    sim <- function(...) {
      mrgsim_df(mod, data, obsaug = TRUE, nocb = nocb, end = -1, ...)
    }
    a <- sim()
    
    b <- sim(solver = "tsit")
    expect_equal(a$time, b$time)
    expect_lt(max_rel_diff(b, a, c("GUT", "CENT", "RESP")), 1e-6)
    
    b <- sim(solver = "vern")
    expect_equal(a$time, b$time)
    expect_lt(max_rel_diff(b, a, c("GUT", "CENT", "RESP")), 1e-6)
  }
})

test_that("solvers work with custom tolerances and hmax", {
  e <- ev(amt = 100)
  
  scalar <- update(mod_house, rtol = 1e-8, atol = 1e-8)
  
  a <- mrgsim_df(scalar, events = e)
  
  mod <- custom_rtol(mod_house, .default = 1e-8)
  mod <- custom_atol(mod, .default = 1e-8)
  
  expect_equal(mod@itol, 4)
  expect_true(all(mod@vec_rtol == 1e-8))
  expect_true(all(mod@vec_atol == 1e-8))
  
  b <- mrgsim_df(mod, events = e, solver = "tsit")
  expect_lt(max_rel_diff(b, a, cols_house), 1e-6)
  
  b <- mrgsim_df(mod, events = e, solver = "tsit", hmax = 0.1)
  expect_lt(max_rel_diff(b, a, cols_house), 1e-6)
  
  b <- mrgsim_df(mod, events = e, solver = "vern")
  expect_lt(max_rel_diff(b, a, cols_house), 1e-6)
  
  b <- mrgsim_df(mod, events = e, solver = "vern", hmax = 0.1)
  expect_lt(max_rel_diff(b, a, cols_house), 1e-6)
})

test_that("verbose reports steps for tsit and vern, not lsoda", {
  e <- ev(amt = 100, ii = 12, addl = 3)
  mod <- update(mod_house, verbose = TRUE)
  
  txt <- capture.output(mrgsim(mod, events = e, end = 48))
  expect_false(any(grepl("accepted steps", txt)))
  
  txt <- capture.output(mrgsim(mod, events = e, end = 48, solver = "tsit"))
  expect_match(txt, "solver = tsit; accepted steps: [0-9]+", all = FALSE)
  
  txt <- capture.output(mrgsim(mod, events = e, end = 48, solver = "vern"))
  expect_match(txt, "solver = vern; accepted steps: [0-9]+", all = FALSE)
})

test_that("solver() gets and sets the solver", {
  expect_identical(solver(mod_house), "lsoda")
  
  mod <- solver(mod_house, "tsit")
  expect_identical(solver(mod), "tsit")
  expect_identical(mod@advan, 54)
  
  mod <- solver(mod, "vern", rtol = 1e-8, atol = 1e-10)
  expect_identical(solver(mod), "vern")
  expect_equal(mod@rtol, 1e-8)
  expect_equal(mod@atol, 1e-10)
  
  expect_error(solver(mod_house, "foo"), "solver must be")
  expect_error(solver(mod_house, rtol = 1e-8), "name")
  expect_error(solver(1), "model object")
})
