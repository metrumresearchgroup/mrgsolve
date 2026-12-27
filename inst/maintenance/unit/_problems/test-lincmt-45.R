# Extracted from test-lincmt.R:45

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
k <- mrgsolve:::lincmt_symbols("K111", 10)
