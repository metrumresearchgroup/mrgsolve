# Extracted from test-lincmt.R:28

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")

# test -------------------------------------------------------------------------
k <- mrgsolve:::lincmt_symbols(c("K12", "K10"), 12)
