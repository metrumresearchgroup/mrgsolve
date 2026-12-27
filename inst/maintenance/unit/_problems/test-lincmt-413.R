# Extracted from test-lincmt.R:413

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
code <- sub("\\$CMT GUT CENT PERIPH", "$CMT GUT CENT PERIPH AUC", code_expm)
code <- paste(code, "$LINCMT dxdt_AUC = SS_ADVANCE ? 0.0 : CENT/V;")
mod <- mcode("lincmt-ssauc", code)
ref <- solver(mod, "lsoda", rtol = 1e-10, atol = 1e-12)
