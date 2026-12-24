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
