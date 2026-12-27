# Extracted from test-lincmt.R:64

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")

# test -------------------------------------------------------------------------
expect_error(mrgsolve:::lincmt_symbols(c("K12", "K15"), 3), regexp = "K15")
