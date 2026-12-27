# Extracted from test-lincmt.R:439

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
cases <- list(
    defective = "$CMT A B\n$MAIN double K12 = 0.3; double K20 = 0.3;",
    transit = "$CMT A B C D\n$MAIN double K12 = 1; double K23 = 1; double K34 = 1; double K40 = 0.5;",
    loop = "$CMT A B C\n$MAIN double K12 = 2; double K23 = 2; double K31 = 2; double K10 = 0.1;",
    closed = "$CMT A B\n$MAIN double K12 = 0.5; double K21 = 0.2;",
    stiff = "$CMT A B C\n$MAIN double K12 = 1000; double K21 = 900; double K23 = 0.01; double K30 = 0.02;"
  )
e <- c(
    ev(amt = 100, cmt = 1),
    ev(amt = 30, cmt = 2, rate = 5, time = 20)
  )
for(i in seq_along(cases)) {
    b <- mcode(paste0("lin-edge-", i), paste(cases[[i]], "\n$LINCMT"))
    a <- solver(b, "lsoda", rtol = 1e-11, atol = 1e-13)
    x <- as.matrix(mrgsim(a, e, end = 100, delta = 0.37))
    y <- as.matrix(mrgsim(b, e, end = 100, delta = 0.37))
    expect_equal(y, x, tolerance = 1e-7, info = names(cases)[i])
  }
