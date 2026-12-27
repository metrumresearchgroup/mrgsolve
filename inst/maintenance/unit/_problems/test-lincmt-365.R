# Extracted from test-lincmt.R:365

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")
code_expm <- '
$PARAM CL = 1, V = 20, KA = 1, Q = 2, V2 = 40
$CMT GUT CENT PERIPH
$MAIN
double K12 = KA;
double K20 = CL/V;
double K23 = Q/V;
double K32 = Q/V2;
$TABLE double CP = CENT/V;
$CAPTURE CP
'
mod_exp <- mcode("lincmt-expm", paste(code_expm, "$LINCMT"))
expect_lsoda <- function(mod, data, tolerance = 1e-6, ...) {
  ref <- solver(mod, "lsoda", rtol = 1e-10, atol = 1e-12)
  a <- mrgsim_df(ref, data, ...)
  b <- mrgsim_df(mod, data, ...)
  expect_equal(b, a, tolerance = tolerance)
  invisible(b)
}

# test -------------------------------------------------------------------------
expect_equal(mod_exp@advan, 5)
e <- c(
    ev(amt = 100, cmt = 1, addl = 3, ii = 12),
    ev(amt = 50, cmt = 2, rate = 10, time = 30)
  )
expect_lsoda(mod_exp, e, end = 96, delta = 0.5)
