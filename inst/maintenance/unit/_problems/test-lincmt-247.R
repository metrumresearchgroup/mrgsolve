# Extracted from test-lincmt.R:247

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")

# test -------------------------------------------------------------------------
expect_silent(
    mcode("lincmt-comment", '
    $CMT A B
    $MAIN
    // K9T9 is not a rate constant
    double K12 = 1; 
    $LINCMT
    ', compile = FALSE, quiet = TRUE)
  )
mod <- mcode("lincmt-define", '
  $CMT A
  $GLOBAL
  #define K10 0.3
  $LINCMT
  ', quiet = TRUE)
out <- mrgsim_df(
    mod,
    ev(amt = 100),
    end = 10,
    delta = 2,
    rtol = 1e-10,
    atol = 1e-12
  )
df <- out[out$time > 0, ]
expect_equal(df$A, 100 * exp(-0.3 * df$time), tolerance = 1e-6)
