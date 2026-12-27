# Extracted from test-lincmt.R:43

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")

# test -------------------------------------------------------------------------
expect_error(
    mrgsolve:::lincmt_symbols(c("K111", "K1T2"), 11),
    regexp = "ambiguous.*K1T11 or K11T1"
  )
