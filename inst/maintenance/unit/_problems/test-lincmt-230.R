# Extracted from test-lincmt.R:230

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")

# test -------------------------------------------------------------------------
expect_silent(
    mcode("lincmt-comment", '
    $CMT A B
    $MAIN
    // K9T9 is not a rate constant
    double K12 = 1; 
    $LINCMT
    ', compile = FALSE, quiet = TRUE)
  )
