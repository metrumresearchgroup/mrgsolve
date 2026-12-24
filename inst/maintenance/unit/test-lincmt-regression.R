library(testthat)
library(mrgsolve)

test_that("amount units, changing intervals and batching preserve the analytical solution", {
  mod <- mcode("lin-scale", '
  $PARAM K10 = 0.1, INPUT = 0
  $CMT CENT
  $LINCMT
  dxdt_CENT += INPUT;
  ', quiet = TRUE)
  ref <- -expm1(-0.1) / 0.1
  for(rate in c(1, 1e12, 1e15)) {
    for(input in c(0, rate)) {
      dose <- ev(amt = 2 * rate, rate = rate, ID = 1:9)
      run <- function(d) {
        out <- mrgsim_df(mod, d, param = list(INPUT = input), end = 1)
        out$CENT[out$time == 1] / (rate + input)
      }
      # Exercise both transition reuse and changing intervals on the same matrix.
      out <- mrgsim_df(mod, ev(amt = 2 * rate, rate = rate),
                        param = list(INPUT = input), end = 1, add = c(0.125, 0.375, 0.75))
      expect_equal(out$CENT / (rate + input), -expm1(-0.1 * out$time) / 0.1,
                   tolerance = 1e-11)
      expect_equal(run(dose), rep(ref, 9), tolerance = 1e-11)
      expect_equal(run(ev(amt = 2 * rate, rate = rate)), ref, tolerance = 1e-11)
    }
  }
})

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

test_that("generated balances cannot be overwritten by another generator", {
  for(block in c("$VCMT B", "$TRANSIT n = 2, tr = 1")) {
    code <- paste("$PARAM K12 = 1", "$CMT A", block, "$LINCMT", sep = "\n")
    expect_error(mcode("lin-conflict", code, compile = FALSE), "can't be used")
  }
})

test_that("solver precedence and time dependence survive solver changes", {
  code <- '$PARAM K10 = 0.1
  $CMT CENT
  $LINCMT
  dxdt_CENT -= SOLVERTIME * CENT;'
  read <- function(...) mcode("lin-time", code, compile = FALSE, quiet = TRUE, ...)
  expect_error(read(), "SOLVERTIME")
  mod <- read(solv = "lsoda")
  expect_equal(solver(mod), "lsoda")
  expect_error(solver(mod, "expm"), "SOLVERTIME")
  expect_equal(solver(solver(mod, "vern")), "vern")
  code <- paste("$PLUGIN nm-vars", sub("SOLVERTIME", "T", code), sep = "\n")
  expect_error(read(), "SOLVERTIME")
  code <- '$PARAM K10 = 0.1
  $CMT CENT
  $LINCMT
  /* SOLVERTIME */'
  expect_equal(solver(read()), "expm")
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

test_that("repeated intervals respect input and matrix changes after decomposition", {
  mod <- mcode("lin-transition", '
  $PARAM K10 = 0.2, INPUT = 0
  $CMT A
  $LINCMT
  dxdt_A += INPUT;
  ', quiet = TRUE)
  # Both matrices reach the eigen path with dt = 2. The second must
  # discard the first matrix's factors even though the interval matches.
  d <- data.frame(
    ID = 1,
    time = cumsum(c(0, 1, 2, 3, 2, 2, 2, 2, 1, 3, 2, 2, 2)),
    K10 = c(rep(0.25, 8), rep(0.125, 5)),
    INPUT = c(0, 0, 0, 0, 0, 0, 5, 5, 5, 5, 5, 0, 0)
  )
  out <- mrgsim_df(mod, d, init = list(A = 10), nocb = TRUE)
  expected <- 10
  for(i in 2:nrow(d)) {
    z <- -d$K10[i] * (d$time[i] - d$time[i-1])
    expected[i] <- expected[i-1] * exp(z) - d$INPUT[i] * expm1(z) / d$K10[i]
  }
  expect_equal(out$A, expected, tolerance = 1e-12)

  expect_error(mrgsim(mod, param = list(K10 = 1e25, INPUT = 1e280), end = 1),
               "non-finite.*probe.*scale")
  expect_error(mrgsim(mod, param = list(K10 = -1000), end = 1),
               "matrix exponential")
  # The exponential is finite until the normalized input column is rescaled.
  expect_error(mrgsim(mod, param = list(K10 = 0, INPUT = 1e308), end = 2, delta = 2),
               "non-finite matrix exponential")
})

test_that("a one-bit change in a transfer rate invalidates the transition", {
  mod <- mcode("lin-reservoir", '
  $PARAM K12 = 0.25, OUT = 0
  $CMT A B
  $LINCMT
  dxdt_A = 0;
  dxdt_B -= OUT;
  ', quiet = TRUE)
  d <- data.frame(ID = 1, time = 0:2, K12 = c(0.25, 0.25, 0.25 + 2^-54))
  out <- mrgsim_df(mod, d, init = list(A = 2^54), param = list(OUT = 2^52),
                   nocb = TRUE)
  expect_equal(out$B, c(0, 0, 1))
})
