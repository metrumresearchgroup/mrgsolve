# Extracted from test-lincmt.R:314

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")

# test -------------------------------------------------------------------------
x <- mrgsolve:::lincmt_parse(
    c("CL", "K1", "K12", "K1T2", "K123", "K01", "K1T01", "K99", "K12", NA), 3
  )
