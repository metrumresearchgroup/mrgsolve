# Extracted from test-lincmt.R:138

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")

# test -------------------------------------------------------------------------
expect_error(
    mcode("lincmt-dup", '
    $PARAM K10 = 0.1
    $CMT A
    $LINCMT
    $LINCMT
    ', compile = FALSE, quiet = TRUE),
    regexp = "only one is allowed"
  )
