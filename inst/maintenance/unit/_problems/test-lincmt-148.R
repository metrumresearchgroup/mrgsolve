# Extracted from test-lincmt.R:148

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")

# test -------------------------------------------------------------------------
mod <- mcode("lincmt-block", '
  $CMT A
  $MAIN
  double K10 = 0.1;
  $LINCMT
  ', compile = FALSE, quiet = TRUE)
expect_equal(mod$lincmt, "dxdt_A = -K10*A;")
