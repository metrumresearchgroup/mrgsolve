# Extracted from test-lincmt.R:170

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")

# test -------------------------------------------------------------------------
mod <- modlib(
    "pk2lin",
    end = 48,
    delta = 1,
    rtol = 1e-10,
    atol = 1e-12,
    quiet = TRUE
  )
