library(testthat)
library(mrgsolve)

test_that("fixed rates and macro expressions give the intended balances", {
  mod <- mcode("lin-fixed", '
  $GLOBAL
  #define K12 0.1 + 0.9
  $FIXED K20 = 0.3
  $CMT A B
  $LINCMT
  ', quiet = TRUE)
  out <- mrgsim_df(mod, ev(amt = 100), end = 3)
  expect_equal(tail(out$A, 1), 100 * exp(-3))
  expect_equal(tail(out$B, 1), 100 * (exp(-0.9) - exp(-3)) / 0.7)

  file <- tempfile(fileext = ".cpp")
  mwrite_cpp(mod, file)
  back <- mread(basename(file), dirname(file), quiet = TRUE)
  expect_equal(mrgsim_df(back, ev(amt = 100), end = 3), out)
})

test_that("autodeclared rates have to be assigned before derivative evaluation", {
  code <- '$PLUGIN autodec
  $CMT CENT
  $PARAM RATEK = 0.1
  $LINCMT'
  read <- function(block) {
    mcode("lin-auto", paste(code, block, "K10 = RATEK;", sep = "\n"),
          compile = FALSE, quiet = TRUE)
  }
  expect_length(read("$MAIN")$lincmt, 1)
  for(block in c("", "$TABLE", "$EVENT")) {
    expect_error(read(block), "K10")
  }
})

test_that("small downstream amounts survive cancellation in real and complex modes", {
  mod <- mcode("lin-modes", '
  $PARAM K12 = 1e-6, K23 = 2e-6, K31 = 0
  $CMT A B C
  $LINCMT
  ', quiet = TRUE)
  # Enter the eigen path after two distinct intervals, then alternate
  # irregular steps with repeats of the last direct transition.
  t <- c(0, 1, 3, 7, 11, 13, 18, 21, 24, 31)
  for(amt in c(1e12, 1e15)) {
    d <- data.frame(ID = 1, time = t, evid = as.integer(t == 0),
                    cmt = 1, amt = amt * (t == 0))
    k <- 1 / sqrt(amt)
    out <- mrgsim_df(mod, d, init = list(C = 1), param = list(K12 = k, K23 = 2*k))
    expected <- 1 + amt * (-expm1(-k*t))^2
    expect_lt(max(abs(out$C / expected - 1)), 1e-10)

    # Equal rates around a loop give a Poisson number of transfers.
    # C is occupied after 2, 5, 8, ... transfers. Here k*t <= 3.1e-5.
    out <- mrgsim_df(mod, d, param = list(K12 = k, K23 = k, K31 = k))
    expected <- amt * (dpois(2, k*t) + dpois(5, k*t))
    expect_lt(max(abs(out$C - expected) / pmax(1, expected)), 1e-10)
  }
})

test_that("random linear systems agree with direct advances on the largest-amount scale", {
  mod <- mcode("lin-normwise", '
  $PARAM K10 = 0.5, K12 = 0.25, K23 = 0.125, K34 = 0.25
  $CMT A B C D
  $LINCMT
  ', quiet = TRUE)
  cmts <- c("A", "B", "C", "D")
  set.seed(3907)
  for(trial in seq_len(12)) {
    # Each matrix sees a direct transition hit, then three distinct intervals.
    # Revisit the last direct transition at a repeated eigen dt.
    dt <- rep(c(1, 1, 2, 3, 2, 3, 3), 2)
    d <- data.frame(ID = 1, time = c(0, cumsum(dt)))
    for(k in c("K10", "K12", "K23", "K34")) {
      rates <- sample(1:32, 2) / 64
      d[[k]] <- rep(rates, c(8, 7))
    }
    initial <- setNames(10^runif(4, -4, 8), cmts)
    out <- mrgsim_df(mod, d, init = as.list(initial), nocb = TRUE)
    expected <- matrix(0, nrow(d), length(cmts), dimnames = list(NULL, cmts))
    expected[1, ] <- initial
    for(i in seq_along(dt)) {
      # A fresh simulation with just one advance always uses the direct method.
      pars <- as.list(d[i + 1, names(param(mod)), drop = FALSE])
      step <- mrgsim_df(mod, init = as.list(expected[i, ]), param = pars,
                        end = dt[i], delta = dt[i])
      expected[i + 1, ] <- unlist(step[2, cmts])
    }
    error <- abs(as.matrix(out[cmts]) - expected)
    expect_lt(max(error / apply(abs(expected), 1, max)), 1e-11)
  }
})

test_that("direct-only propagation preserves a small upstream terminal amount", {
  mod <- mcode("lin-direct-tail", '
  $PARAM K12=.024, K13=.81, K10=1.36, K21=.023, K23=.56, K24=.002, K20=1.17,
         K34=.01, K30=2.54, K43=1.03
  $CMT A B C D
  $LINCMT
  ', solver = "expm_full", quiet = TRUE)
  expect_identical(solver(mod), "expm_full")
  obs <- data.frame(ID = 1, time = c(0, 0.01, 0.03, 0.1, 7, 10.5))
  # No path connects D to B. A single direct advance supplies the reference.
  ref <- mrgsim_df(mod, end = 10.5, delta = 10.5, init = list(B = 36))
  out <- mrgsim_df(mod, obs, init = list(B = 36, D = 3e14))
  expect_lt(abs(tail(out$B, 1) / tail(ref$B, 1) - 1), 1e-12)
})

# The input to the system is the infusion rate. These tests change it by
# infusion records to check that a cached transition or eigenbasis is not
# reused when the input, interval or matrix changes.

test_that("amount units, changing intervals and batching preserve the analytical solution", {
  mod <- mcode("lin-scale", '
  $PARAM K10 = 0.1
  $CMT CENT
  $LINCMT
  ', quiet = TRUE)
  ref <- -expm1(-0.1) / 0.1
  for(rate in c(1, 1e12, 1e15)) {
    for(extra in c(0, rate)) {
      # an overlapping second infusion into the same compartment doubles the input
      dose <- ev(amt = 2 * rate, rate = rate)
      if(extra > 0) dose <- c(dose, ev(amt = 2 * extra, rate = extra))
      run <- function(d) {
        out <- mrgsim_df(mod, d, end = 1)
        out$CENT[out$time == 1] / (rate + extra)
      }
      # Exercise both transition reuse and changing intervals on the same matrix.
      out <- mrgsim_df(mod, dose, end = 1, add = c(0.125, 0.375, 0.75))
      expect_equal(out$CENT / (rate + extra), -expm1(-0.1 * out$time) / 0.1,
                   tolerance = 1e-11)
      expect_equal(run(dose), ref, tolerance = 1e-11)
      expect_equal(run(as.data.frame(dose)[rep(seq_len(nrow(dose)), 9), ] |>
                         transform(ID = rep(1:9, each = nrow(dose)))),
                   rep(ref, 9), tolerance = 1e-11)
    }
  }
})

test_that("repeated intervals respect input and matrix changes after decomposition", {
  mod <- mcode("lin-transition", '
  $PARAM K10 = 0.2
  $CMT A
  $LINCMT
  ', quiet = TRUE)
  # Both matrices reach the eigen path with dt = 2. The second must
  # discard the first matrix's factors even though the interval matches. An
  # infusion of 5 runs over the intervals ending at rows 7 to 11.
  time <- cumsum(c(0, 1, 2, 3, 2, 2, 2, 2, 1, 3, 2, 2, 2))
  K10 <- c(rep(0.25, 8), rep(0.125, 5))
  input <- c(0, 0, 0, 0, 0, 0, 5, 5, 5, 5, 5, 0, 0)
  obs <- data.frame(ID = 1, time = time, K10 = K10, evid = 0, amt = 0, rate = 0, cmt = 1)
  inf <- data.frame(ID = 1, time = time[6], K10 = K10[6], evid = 1, 
                    amt = 5 * (time[11] - time[6]), rate = 5, cmt = 1)
  d <- rbind(obs, inf)
  d <- d[order(d$time, -d$evid), ]
  out <- mrgsim_df(mod, d, init = list(A = 10), nocb = TRUE)
  out <- out[!duplicated(out$time, fromLast = TRUE), ]
  expected <- 10
  for(i in 2:length(time)) {
    z <- -K10[i] * (time[i] - time[i-1])
    expected[i] <- expected[i-1] * exp(z) - input[i] * expm1(z) / K10[i]
  }
  expect_equal(out$A, expected, tolerance = 1e-12)
})

test_that("a changed matrix invalidates the transition when the interval repeats", {
  mod <- mcode("lin-same-dt", '
  $PARAM K12 = 0.25, K20 = 0.1
  $CMT A B
  $LINCMT
  ', quiet = TRUE)
  # every interval has dt = 1, so only a change of matrix can force a new transition
  d <- data.frame(ID = 1, time = 0:7, K12 = rep(c(0.25, 0.5, 0.25, 1), c(3, 2, 1, 2)),
                  K20 = rep(c(0.1, 0.2), c(5, 3)))
  for(name in c("expm", "expm_full")) {
    m <- solver(mod, name)
    out <- mrgsim_df(m, d, init = list(A = 100, B = 10), nocb = TRUE)
    # A fresh simulation with one advance always computes the transition directly.
    expected <- matrix(c(100, 10), nrow(d), 2, byrow = TRUE)
    for(i in 2:nrow(d)) {
      step <- mrgsim_df(m, init = list(A = expected[i - 1, 1], B = expected[i - 1, 2]),
                        param = as.list(d[i, c("K12", "K20")]), end = 1, delta = 1)
      expected[i, ] <- unlist(step[2, c("A", "B")])
    }
    expect_equal(unname(as.matrix(out[c("A", "B")])), expected, tolerance = 1e-13)
  }
})
