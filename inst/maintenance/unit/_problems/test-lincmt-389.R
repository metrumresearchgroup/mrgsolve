# Extracted from test-lincmt.R:389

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
d <- data.frame(
    ID = 1,
    time = c(0, 6, 6, 10, 20, 30, 41),
    amt = c(100, 0, 50, 0, 0, 0, 0),
    cmt = c(1, 1, 2, 1, 1, 1, 1),
    rate = c(0, 0, 10, 0, 0, 0, 0),
    addl = c(2, 0, 0, 0, 0, 0, 0),
    ii = c(24, 0, 0, 0, 0, 0, 0),
    evid = c(1, 0, 1, 0, 0, 0, 0),
    CL = c(1, 1, 1, 3, 0.5, 2, 4)
  )
b <- expect_lsoda(mod_exp, d, end = 72, delta = 0.7, add = c(10, 20, 30, 41))
