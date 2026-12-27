# Extracted from test-lincmt.R:94

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")

# test -------------------------------------------------------------------------
expect_error(
    mcode(
      "lincmt-nocmt",
      "$LINCMT\n$MAIN\ndouble K12 = 1;",
      compile = FALSE,
      quiet = TRUE
    ),
    regexp = "requires compartments"
  )
