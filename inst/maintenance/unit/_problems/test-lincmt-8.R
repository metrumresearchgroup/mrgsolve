# Extracted from test-lincmt.R:8

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")

# test -------------------------------------------------------------------------
k <- mrgsolve:::lincmt_symbols(c("CL", "K12", "K21", "K10", "KA", "V"), 3)
