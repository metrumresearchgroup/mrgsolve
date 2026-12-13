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

# F, ALAG, D, and R come from the dose's own data set row in both nocb = TRUE
# and nocb = FALSE.
#
# The oracle is independent of either mode: the model is linear and CL, V, KA
# are constant, so the expected profile is the superposition of single-dose
# simulations, each run with only that dose row's values.
#
# After the oracle is generated, we simulate a regular data set under 
# locf or nocb and compare. 
#



library(testthat)
library(mrgsolve)
Sys.setenv(R_TESTS="")
options("mrgsolve_mread_quiet"=TRUE)

code <- '
$PARAM 
CL = 5, V = 50, KA = 0.15, FV = 1, LAGV = 0
DURV = 0, RATEV = 0, JUNK = 0
$CMT GUT CENT
$PKMODEL advan = 2
$MAIN
F_GUT = FV;
ALAG_GUT = LAGV;
D_GUT = DURV;
R_GUT = RATEV;
'

mod <- mcode("test-locf-dose-params", code, quiet = TRUE)

dose_time <- c(0, 24, 48, 72)

# Adjacent rows always differ so a stale (previous-row) value never matches
vals <- list(
  FV    = c(0.5, 1.0, 0.25, 0.75),
  FV0   = c(0.5, 0, 1.0, 0.25),
  LAGV  = c(1, 3, 0.5, 2),
  DURV  = c(2, 6, 3, 8),
  RATEV = c(250, 100, 400, 150)
)

# Observation times never coincide with dose times or dose time + lag
obs <- sort(c(seq(0.37, 110, by = 1.9), 5.123, 29.77, 52.71, 77.31))

# Make the per-dose values of FV, LAGV, DURV, and RATEV for one test case.
# `target` is the dose parameter under test; the rest are neutral. `lag`
# sets ALAG for targets other than LAGV.
make_pars <-function(target, lag = "none") {
  p <- list(FV = 1, LAGV = 0, DURV = 0, RATEV = 0)
  p <- lapply(p, rep, length(dose_time))
  tcol <- if(target == "FV0") "FV" else target
  p[[tcol]] <- vals[[target]]
  if(target != "LAGV") {
    p$LAGV <- switch(
      lag, 
      none = rep(0, 4), 
      constant = rep(1.5, 4), 
      varying = vals$LAGV
    )
  }
  p
}

# Make a one-subject dosing data set from the values in `p`. `rows` picks which
# doses to include; `dense = TRUE` adds observation rows between doses with
# junk dose-parameter values.
make_data <- function(p, rows = seq_along(dose_time), dense = FALSE) {
  rate <- if(any(p$DURV > 0)) -2 else if(any(p$RATEV > 0)) -1 else 0
  d <- data.frame(
    ID = 1, 
    time = dose_time[rows], 
    evid = 1, 
    cmt = 1, 
    amt = 1000, 
    rate = rate,
    FV = p$FV[rows], 
    LAGV = p$LAGV[rows], 
    DURV = p$DURV[rows],
    RATEV = p$RATEV[rows], 
    JUNK = 0
  )
  if(dense) {
    # Observation rows between doses carry wild dose-parameter values that
    # must not leak into any dose
    ob <- data.frame(
      ID = 1, 
      time = dose_time + 12, 
      evid = 0, 
      cmt = 1, 
      amt = 0, 
      rate = 0,
      FV = 9, 
      LAGV = 9,
      DURV = 9, 
      RATEV = 9, 
      JUNK = 1
    )
    d <- rbind(d, ob)
    d <- d[order(d$time, -d$evid), ]
  }
  d
}

sim <- function(d, nocb) {
  o <- mrgsim_df(
    mod, 
    data = d, 
    nocb = nocb, 
    recsort = 3, 
    end = -1,
    add = obs, 
    obsaug = TRUE
  )
  o <- o[o$time %in% obs, c("time", "GUT", "CENT")]
  rownames(o) <- NULL
  o
}

# Sum of single-dose simulations, using the dose parameter values in `p`
#  1. For each dose time, make a data set with only that dose row
#  2. Simulate it alone
#  3. Add its GUT and CENT to the running total (superposition, since the
#     model is linear); rows line up because every run uses the same `obs` times
oracle <- function(p) {
  total <- NULL
  for(r in seq_along(dose_time)) {
    o <- sim(make_data(p, rows = r), nocb = TRUE)
    if(is.null(total)) {
      total <- o
    } else {
      total$GUT <- total$GUT + o$GUT
      total$CENT <- total$CENT + o$CENT
    }
  }
  total
}

# Expect each dose to use the values from its own row: simulate all doses
# together under one `nocb` setting and compare to `oracle(p)`, where `p` holds
# the per-dose values for `target` (with ALAG set by `lag` unless the target is
# LAGV, which is its own lag)
expect_own_row <- function(target, lag, nocb, dense) {
  p <- make_pars(target, lag)
  ref <- oracle(p)
  o <- sim(make_data(p, dense = dense), nocb)
  info <- paste(target, lag, "dense", dense, "nocb", nocb)
  expect_identical(o$time, ref$time, info = info)
  expect_equal(o$GUT, ref$GUT, tolerance = 1e-8, info = info)
  expect_equal(o$CENT, ref$CENT, tolerance = 1e-8, info = info)
}

test_that("F comes from the dose record: nocb", {
  expect_own_row("FV", lag = "none", nocb = TRUE, dense = FALSE)
  expect_own_row("FV", lag = "none", nocb = TRUE, dense = TRUE)
  expect_own_row("FV", lag = "constant", nocb = TRUE, dense = FALSE)
  expect_own_row("FV", lag = "constant", nocb = TRUE, dense = TRUE)
  expect_own_row("FV", lag = "varying", nocb = TRUE, dense = FALSE)
  expect_own_row("FV", lag = "varying", nocb = TRUE, dense = TRUE)
})

test_that("F comes from the dose record: locf", {
  expect_own_row("FV", lag = "none", nocb = FALSE, dense = FALSE)
  expect_own_row("FV", lag = "none", nocb = FALSE, dense = TRUE)
  expect_own_row("FV", lag = "constant", nocb = FALSE, dense = FALSE)
  expect_own_row("FV", lag = "constant", nocb = FALSE, dense = TRUE)
  expect_own_row("FV", lag = "varying", nocb = FALSE, dense = FALSE)
  expect_own_row("FV", lag = "varying", nocb = FALSE, dense = TRUE)
})

test_that("F = 0 on one dose comes from the dose record: nocb", {
  expect_own_row("FV0", lag = "none", nocb = TRUE, dense = FALSE)
  expect_own_row("FV0", lag = "none", nocb = TRUE, dense = TRUE)
  expect_own_row("FV0", lag = "constant", nocb = TRUE, dense = FALSE)
  expect_own_row("FV0", lag = "constant", nocb = TRUE, dense = TRUE)
  expect_own_row("FV0", lag = "varying", nocb = TRUE, dense = FALSE)
  expect_own_row("FV0", lag = "varying", nocb = TRUE, dense = TRUE)
})

test_that("F = 0 on one dose comes from the dose record: locf", {
  expect_own_row("FV0", lag = "none", nocb = FALSE, dense = FALSE)
  expect_own_row("FV0", lag = "none", nocb = FALSE, dense = TRUE)
  expect_own_row("FV0", lag = "constant", nocb = FALSE, dense = FALSE)
  expect_own_row("FV0", lag = "constant", nocb = FALSE, dense = TRUE)
  expect_own_row("FV0", lag = "varying", nocb = FALSE, dense = FALSE)
  expect_own_row("FV0", lag = "varying", nocb = FALSE, dense = TRUE)
})

test_that("ALAG comes from the dose record: nocb", {
  expect_own_row("LAGV", lag = "varying", nocb = TRUE, dense = FALSE)
  expect_own_row("LAGV", lag = "varying", nocb = TRUE, dense = TRUE)
})

test_that("ALAG comes from the dose record: locf", {
  expect_own_row("LAGV", lag = "varying", nocb = FALSE, dense = FALSE)
  expect_own_row("LAGV", lag = "varying", nocb = FALSE, dense = TRUE)
})

test_that("D comes from the dose record: nocb", {
  expect_own_row("DURV", lag = "none", nocb = TRUE, dense = FALSE)
  expect_own_row("DURV", lag = "none", nocb = TRUE, dense = TRUE)
  expect_own_row("DURV", lag = "constant", nocb = TRUE, dense = FALSE)
  expect_own_row("DURV", lag = "constant", nocb = TRUE, dense = TRUE)
  expect_own_row("DURV", lag = "varying", nocb = TRUE, dense = FALSE)
  expect_own_row("DURV", lag = "varying", nocb = TRUE, dense = TRUE)
})

test_that("D comes from the dose record: locf", {
  expect_own_row("DURV", lag = "none", nocb = FALSE, dense = FALSE)
  expect_own_row("DURV", lag = "none", nocb = FALSE, dense = TRUE)
  expect_own_row("DURV", lag = "constant", nocb = FALSE, dense = FALSE)
  expect_own_row("DURV", lag = "constant", nocb = FALSE, dense = TRUE)
  expect_own_row("DURV", lag = "varying", nocb = FALSE, dense = FALSE)
  expect_own_row("DURV", lag = "varying", nocb = FALSE, dense = TRUE)
})

test_that("R comes from the dose record: nocb", {
  expect_own_row("RATEV", lag = "none", nocb = TRUE, dense = FALSE)
  expect_own_row("RATEV", lag = "none", nocb = TRUE, dense = TRUE)
  expect_own_row("RATEV", lag = "constant", nocb = TRUE, dense = FALSE)
  expect_own_row("RATEV", lag = "constant", nocb = TRUE, dense = TRUE)
  expect_own_row("RATEV", lag = "varying", nocb = TRUE, dense = FALSE)
  expect_own_row("RATEV", lag = "varying", nocb = TRUE, dense = TRUE)
})

test_that("R comes from the dose record: locf", {
  expect_own_row("RATEV", lag = "none", nocb = FALSE, dense = FALSE)
  expect_own_row("RATEV", lag = "none", nocb = FALSE, dense = TRUE)
  expect_own_row("RATEV", lag = "constant", nocb = FALSE, dense = FALSE)
  expect_own_row("RATEV", lag = "constant", nocb = FALSE, dense = TRUE)
  expect_own_row("RATEV", lag = "varying", nocb = FALSE, dense = FALSE)
  expect_own_row("RATEV", lag = "varying", nocb = FALSE, dense = TRUE)
})

test_that("lagged ADDL doses use parent F and ALAG in nocb and locf", {
  # This isn't true for non-lagged doses
  d1 <- data.frame(
    ID = 1, 
    time = 0, 
    evid = 1, 
    cmt = 1, 
    amt = 1000, 
    rate = 0,
    addl = 3, 
    ii = 24, 
    FV = 0.5, 
    LAGV = 2,
    DURV = 0, 
    RATEV = 0,
    JUNK = 0
  )
  d2 <- d1[rep(1, 4), ]
  d2$time <- seq(0, 72, 24)
  d2$addl <- 0
  d2$ii <- 0
  ref <- sim(d2, nocb = TRUE)
  for(nocb in c(TRUE, FALSE)) {
    expect_equal(sim(d1, nocb), ref, tolerance = 1e-8)
  }
})

# With sparse data and constant PK parameters, nocb and locf must agree
# when dose parameters come from the dose record
sparse_data <- function(time, evid = 1, cmt = 1, ...) {
  d <- data.frame(
    ID = 1, 
    time = time, 
    evid = evid, 
    cmt = cmt, 
    amt = 1000,
    rate = 0,
    addl = 0, 
    ii = 0, 
    ss = 0, 
    FV = 1, 
    LAGV = 0,
    DURV = 0, 
    RATEV = 0, 
    JUNK = 0
  )
  args <- list(...)
  for(n in names(args)) d[[n]] <- args[[n]]
  d
}

expect_modes_agree <- function(d, info) {
  nocb <- sim(d, nocb = TRUE)
  locf <- sim(d, nocb = FALSE)
  expect_equal(locf, nocb, tolerance = 1e-8, info = info)
}

test_that("steady state doses with lag: locf matches nocb", {
  d <- sparse_data(
    c(0, 48), 
    ss = 1, 
    ii = 12, 
    amt = 100,
    FV = c(0.5, 1), 
    LAGV = c(1, 3)
  )
  expect_modes_agree(d, "ss bolus")
  d$rate <- -2
  d$DURV <- c(2, 5)
  expect_modes_agree(d, "ss infusion")
})

test_that("infusions with lag and addl: locf matches nocb", {
  d <- sparse_data(
    c(0, 40), 
    addl = 2, 
    ii = 8, 
    rate = -2,
    FV = c(0.5, 1), 
    LAGV = c(1, 3), 
    DURV = c(2, 5)
  )
  expect_modes_agree(d, "infusion addl")
})

test_that("evid 4 with lag: locf matches nocb", {
  d <- sparse_data(
    c(0, 30), 
    evid = c(1, 4), 
    FV = c(0.5, 1), 
    LAGV = c(1, 3)
  )
  expect_modes_agree(d, "evid 4")
})

test_that("zero F dose turning a compartment on: locf matches nocb", {
  d <- sparse_data(
    c(0, 24, 48), 
    evid = c(2, 1, 1), 
    cmt = c(-1, 1, 1),
    FV = c(1, 0, 1), 
    LAGV = c(0, 1, 2)
  )
  expect_modes_agree(d, "F = 0 on off compartment")
})

test_that("covariates for PK parameters still advance by locf / nocb", {
  # CL changes on the dose rows; the advance must still use the previous
  # record's CL under locf and the next record's CL under nocb
  m <- mcode("test-locf-cl", '
  $PARAM CL = 1, V = 10, KA = 1, FV = 1
  $CMT GUT CENT
  $PKMODEL advan = 2
  $MAIN F_GUT = FV;
  ', quiet = TRUE)
  d <- data.frame(
    ID = 1, 
    time = c(0, 10), 
    evid = 1, 
    cmt = 2, 
    amt = 100,
    CL = c(1, 4), 
    FV = 1
  )
  at <- function(nocb) {
    mm <- update(m, add = 9.99, end = -1)
    mrgsim_df(mm, data = d, nocb = nocb, recsort = 3, obsaug = TRUE)
  }
  pre <- function(o) o$CENT[o$time == 9.99]
  # Before the second dose: locf advances with CL = 1, nocb with CL = 4
  expect_equal(pre(at(FALSE)), 100 * exp(-1 * 9.99 / 10), tolerance = 1e-6)
  expect_equal(pre(at(TRUE)),  100 * exp(-4 * 9.99 / 10), tolerance = 1e-6)
})

test_that("observation record with cmt = 0 after a dose does not crash locf", {
  # Used to read F[-1] (cmtn() as unsigned) under nocb = FALSE
  # This is fixed with the changes in #1421
  d <- data.frame(
    ID = 1, 
    time = c(0, 12, 24, 36), 
    evid = c(1, 0, 1, 0),
    cmt = c(1, 0, 1, 0), 
    amt = c(1000, 0, 1000, 0),
    FV = c(0.5, 9, 1, 9)
  )
  nocb <- mrgsim_df(mod, data = d, nocb = TRUE)
  expect_equal(nrow(nocb), 4)
  locf <- mrgsim_df(mod, data = d, nocb = FALSE)
  expect_equal(nrow(locf), 4)
})

# All four dose parameters varying together, both dosing compartments,
# several subjects ---------------------------------------------------------
#
# A dose can't use a modeled duration and a modeled rate at once, so rows
# alternate between D-type (modeled duration, rate = -2) and R-type (modeled
# rate, rate = -1). Across the rows F, ALAG, D, and R all vary. Each subject
# gets the same values cyclically shifted so subjects differ and adjacent rows
# always differ.

code_all <- '
$PLUGIN N_CMT
$PARAM CL = 5, V = 50, KA = 0.15, FV = 1, LAGV = 0, DURV = 0, RATEV = 0
$CMT GUT CENT
$PKMODEL advan = 2
$MAIN
F_GUT = FV;    F_CENT = FV;
ALAG_GUT = LAGV; ALAG_CENT = LAGV;
D_GUT = DURV;  D_CENT = DURV;
R_GUT = RATEV; R_CENT = RATEV;
'

mod_all <- mcode("test-locf-dose-params-all", code_all, quiet = TRUE)

all_vals <- list(
  FV    = c(0.5, 1.0, 0.25, 0.75),
  LAGV  = c(1, 3, 0.5, 2),
  DURV  = c(2, 6, 3, 8),
  RATEV = c(250, 100, 400, 150),
  kind  = c("D", "R", "D", "R")
)

# Rotate `x` left by `k`, wrapping around: shift(1:4, 1) is 2, 3, 4, 1
shift <- function(x, k) x[(seq_along(x) - 1 + k) %% length(x) + 1]

# One dose row per `dose_time` for each subject in `ids`, dosing into `cmt`
# (recycled over the four doses). `dense = TRUE` adds observation rows between
# doses with junk dose-parameter values.
make_all_data <- function(cmt, ids = 1:3, dense = FALSE) {
  doses <- lapply(ids, \(id) {
    k <- id - 1
    kind <- shift(all_vals$kind, k)
    data.frame(
      ID = id, 
      time = dose_time, 
      evid = 1, 
      cmt = rep_len(cmt, 4), 
      amt = 1000,
      rate = ifelse(kind == "D", -2, -1),
      FV = shift(all_vals$FV, k), 
      LAGV = shift(all_vals$LAGV, k),
      DURV = ifelse(kind == "D", shift(all_vals$DURV, k), 0),
      RATEV = ifelse(kind == "R", shift(all_vals$RATEV, k), 0)
    )
  })
  d <- do.call(rbind, doses)

  if(dense) {
    ob <- lapply(ids, \(id) {
      data.frame(
        ID = id, 
        time = dose_time + 12, 
        evid = 0, cmt = 1, 
        amt = 0,
        rate = 0, 
        FV = 9, 
        LAGV = 9, 
        DURV = 9, 
        RATEV = 9
      )
    })
    ob <- do.call(rbind, ob)
    d <- rbind(d, ob)
    d <- d[order(d$ID, d$time, -d$evid), ]
  }
  d
}

sim_all <- function(d, nocb) {
  o <- mrgsim_df(
    mod_all, data = d, nocb = nocb, recsort = 3, end = -1,
    add = obs, obsaug = TRUE
  )
  o <- o[o$time %in% obs, c("ID", "time", "GUT", "CENT")]
  rownames(o) <- NULL
  o
}

# Sum of single-dose simulations, by subject
#  1. Keep the dose rows of `d`, dropping any observation rows
#  2. Simulate each dose row alone
#  3. Stack each result on the running total and sum GUT and CENT by ID and
#     time (superposition, since the model is linear)
#  4. Sort by ID and time
oracle_all <- function(d) {
  doses <- d[d$evid == 1, ]
  total <- NULL
  for(i in seq_len(nrow(doses))) {
    o <- sim_all(doses[i, ], nocb = TRUE)
    if(is.null(total)) {
      total <- o
    } else {
      key <- paste(o$ID, o$time)
      total <- rbind(total, o)
      total <- aggregate(cbind(GUT, CENT) ~ ID + time, data = total, FUN = sum)
    }
  }
  total <- total[order(total$ID, total$time), ]
  rownames(total) <- NULL
  total
}

test_that("F, ALAG, D, R all varying, several subjects, GUT and CENT doses", {
  for(cmt in list(1, 2, c(1, 2, 2, 1))) {
    for(dense in c(FALSE, TRUE)) {
      d <- make_all_data(cmt, dense = dense)
      ref <- oracle_all(d)
      info <- paste("cmt", paste(cmt, collapse = ","), "dense", dense)
      for(nocb in c(TRUE, FALSE)) {
        o <- sim_all(d, nocb)
        o <- o[order(o$ID, o$time), ]
        rownames(o) <- NULL
        expect_identical(o$ID, ref$ID, info = info)
        expect_identical(o$time, ref$time, info = info)
        expect_equal(o$GUT, ref$GUT, tolerance = 1e-8,
                     info = paste(info, "nocb", nocb))
        expect_equal(o$CENT, ref$CENT, tolerance = 1e-8,
                     info = paste(info, "nocb", nocb))
      }
    }
  }
})

# ADDL and steady state with D and R varying across subjects ----------------
#
# `addl` and `ss` doses repeat a dose record, so there is no per-record oracle
# like above. Reference: each subject simulated alone with nocb = TRUE (which
# uses the dose record's own values). The multi-subject run in either mode must
# match, which also checks that nothing leaks between subjects. `ii` is long
# enough that infusion duration + lag fits within it, and addl doses finish
# before the next data row.

dose_rows <- function(id, rows, cmt, extra) {
  k <- id - 1
  kind <- shift(all_vals$kind, k)[rows]
  d <- data.frame(
    ID = id, 
    time = dose_time[rows], 
    evid = 1,
     cmt = cmt, 
     amt = 1000,
    rate = ifelse(kind == "D", -2, -1),
    FV = shift(all_vals$FV, k)[rows], 
    LAGV = shift(all_vals$LAGV, k)[rows],
    DURV = ifelse(kind == "D", shift(all_vals$DURV, k)[rows], 0),
    RATEV = ifelse(kind == "R", shift(all_vals$RATEV, k)[rows], 0)
  )
  for(n in names(extra)) d[[n]] <- extra[[n]]
  d
}

# Scenarios for the test below. `rows` picks which dose rows each subject gets
# and `extra` adds the columns that make them repeat (`addl`, `ss`, `ii`).
# Every dose here has a nonzero lag time.
repeat_cases <- list(
  addl_one_row  = list(rows = 1,       extra = list(addl = 3, ii = 24)),
  addl_two_rows = list(rows = 1:2,     extra = list(addl = 1, ii = 12)),
  ss_one_row    = list(rows = 1,       extra = list(ss = 1, ii = 24)),
  ss_two_rows   = list(rows = c(1, 3), extra = list(ss = 1, ii = 24)),
  ss_with_addl  = list(rows = 1,       extra = list(ss = 1, ii = 24, addl = 2))
)

test_that("ADDL and ss with D, R, F, ALAG varying across subjects", {
  for(cmt in c(1, 2)) {
    for(nm in names(repeat_cases)) {
      # Loops: `cmt` doses into GUT or CENT; `nm` picks the repeat scenario
      # (addl, ss, or both); `nocb`, below, checks that nocb and locf both
      # match each subject simulated alone
      cs <- repeat_cases[[nm]]
      d <- lapply(1:3, dose_rows, rows = cs$rows, cmt = cmt, extra = cs$extra)
      d <- do.call(rbind, d)
      ref <- lapply(1:3, \(i) {
        sim_all(d[d$ID == i, ], nocb = TRUE)
      })
      ref <- do.call(rbind, ref)
      for(nocb in c(TRUE, FALSE)) {
        o <- sim_all(d, nocb)
        info <- paste(nm, "cmt", cmt, "nocb", nocb)
        expect_identical(o$time, ref$time, info = info)
        expect_equal(o$GUT, ref$GUT, tolerance = 1e-8, info = info)
        expect_equal(o$CENT, ref$CENT, tolerance = 1e-8, info = info)
      }
    }
  }
})

# Observation and dose records at the same time ------------------------------
#
# Layout used by wrappers (e.g. campsis): observation rows at every time,
# including the dose times, as a separate row either before or after the dose
# row. The dose takes F and ALAG from its own row whichever order the rows are
# in and whatever the observation row carries. Output is compared record for
# record (rows share a time), against one single-dose run per dose with the
# same row layout.

same_time_data <- function(order, obs_value, doses = 1:3) {
  t_obs <- 0:72
  occ_F <- c(0.5, 1.0, 0.25)
  occ_LAG <- c(1, 3, 0.5)
  dose_at <- c(0, 24, 48)
  rows <- lapply(t_obs, function(t) {
    k <- findInterval(t, dose_at)
    prev <- max(findInterval(t - 1e-6, dose_at), 1)
    ov <- if(obs_value == "own") k else if(obs_value == "previous") prev else 0
    ob <- data.frame(
      ID = 1, 
      time = t, 
      evid = 0, 
      cmt = 1, 
      amt = 0,
      FV = if(ov == 0)   9 else occ_F[ov],
      LAGV = if(ov == 0) 9 else occ_LAG[ov],
      DURV = 0, 
      RATEV = 0, 
      rate = 0
    )
    dr <- NULL
    if(t %in% dose_at[doses]) {
      dr <- data.frame(
        ID = 1, 
        time = t, 
        evid = 1, 
        cmt = 1, 
        amt = 1000,
        FV = occ_F[k], 
        LAGV = occ_LAG[k], 
        DURV = 0, 
        RATEV = 0,
        rate = 0
      )
    }
    if(order == "obs_first") rbind(ob, dr) else rbind(dr, ob)
  })
  do.call(rbind, rows)
}

test_that("observation and dose records at the same time", {
  for(order in c("obs_first", "dose_first")) {
    for(obs_value in c("own", "previous", "wild")) {
      info <- paste(order, obs_value)
      # Single-dose references share the layout so records line up
      refs <- lapply(1:3, function(k) {
        d <- same_time_data(order, obs_value, doses = k)
        o <- mrgsim_df(mod, data = d, nocb = TRUE, obsonly = TRUE)
        o$CENT
      })
      ref <- Reduce(`+`, refs)
      d <- same_time_data(order, obs_value)
      for(nocb in c(TRUE, FALSE)) {
        o <- mrgsim_df(mod, data = d, nocb = nocb, obsonly = TRUE)
        expect_equal(nrow(o), sum(d$evid == 0), info = info)
        expect_equal(o$CENT, ref, tolerance = 1e-8,
                     info = paste(info, "nocb", nocb))
      }
    }
  }
})
