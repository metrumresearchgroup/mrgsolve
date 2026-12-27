# Extracted from test-lincmt.R:50

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")

# test -------------------------------------------------------------------------
k <- mrgsolve:::lincmt_symbols(c("K13", "K21"), 2)
