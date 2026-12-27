# Extracted from test-lincmt.R:70

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")

# test -------------------------------------------------------------------------
expect_error(mrgsolve:::lincmt_symbols(c("K12", "K15"), 3), regexp = "K15")
expect_error(mrgsolve:::lincmt_symbols(c("K11"), 3), regexp = "K11")
expect_error(mrgsolve:::lincmt_symbols(c("K1T01"), 3), regexp = "K1T01")
expect_error(mrgsolve:::lincmt_symbols(c("K0T1"), 3), regexp = "K0T1")
expect_error(mrgsolve:::lincmt_symbols(c("K01"), 3), regexp = "K01")
expect_error(mrgsolve:::lincmt_symbols(c("CL", "V"), 3), regexp = "No rate")
expect_error(mrgsolve:::lincmt_symbols("K123", 4), regexp = "interpret")
