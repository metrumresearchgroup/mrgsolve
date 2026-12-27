# Extracted from test-lincmt.R:15

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")

# test -------------------------------------------------------------------------
k <- mrgsolve:::lincmt_symbols(c("K1T2", "K2T0"), 3)
