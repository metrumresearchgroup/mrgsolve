# Extracted from test-lincmt.R:308

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")

# test -------------------------------------------------------------------------
mod <- mcode("lincmt-auc", '
  $PARAM CL = 2, V = 10
  $CMT CENT AUC
  $MAIN
  double K10 = CL/V;
  $LINCMT
  dxdt_AUC = CENT/V;
  ', quiet = TRUE)
out <- mrgsim_df(mod, ev(amt = 100), end = 24, delta = 4, rtol = 1e-10, atol = 1e-12)
df <- out[out$time > 0, ]
expect_equal(df$AUC, 100 / 2 * (1 - exp(-0.2 * df$time)), tolerance = 1e-6)
