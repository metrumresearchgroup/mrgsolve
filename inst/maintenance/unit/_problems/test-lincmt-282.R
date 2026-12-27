# Extracted from test-lincmt.R:282

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")

# test -------------------------------------------------------------------------
code <- '
  $PARAM K12 = 0.5, K20 = 0.2, KE = 0.1
  $CMT A B EFFECT
  $LINCMT
  dxdt_B += 0;
  dxdt_EFFECT = KE*(B - EFFECT);
  '
mod <- mcode("lincmt-user", code, quiet = TRUE)
ref <- mcode("lincmt-user-ref", '
  $PARAM K12 = 0.5, K20 = 0.2, KE = 0.1
  $CMT A B EFFECT
  $ODE
  dxdt_A = -K12*A;
  dxdt_B = K12*A - K20*B;
  dxdt_EFFECT = KE*(B - EFFECT);
  ', quiet = TRUE)
dose <- ev(amt = 100)
out <- mrgsim_df(mod, dose, end = 24, delta = 1, rtol = 1e-10, atol = 1e-12)
ans <- mrgsim_df(ref, dose, end = 24, delta = 1, rtol = 1e-10, atol = 1e-12)
expect_equal(out, ans, tolerance = 1e-8)
