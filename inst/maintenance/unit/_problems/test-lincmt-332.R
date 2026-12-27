# Extracted from test-lincmt.R:332

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")

# test -------------------------------------------------------------------------
expect_error(
    mrgsolve:::lincmt_symbols(c("K12", "K1T2"), 3), regexp = "same flow"
  )
