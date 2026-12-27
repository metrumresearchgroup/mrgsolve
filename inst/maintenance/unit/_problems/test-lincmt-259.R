# Extracted from test-lincmt.R:259

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")

# test -------------------------------------------------------------------------
expect_error(
    mcode("lincmt-late", '
    $CMT A B
    $PARAM K12 = 1
    $LINCMT
    double K20 = 0.1;
    ', compile = FALSE, quiet = TRUE),
    regexp = "K20"
  )
