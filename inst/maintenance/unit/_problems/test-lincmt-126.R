# Extracted from test-lincmt.R:126

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")

# test -------------------------------------------------------------------------
body <- c(
    ODE = "dxdt_A = 0;",
    DES = "dxdt_A = 0;",
    PRED = "dxdt_A = 0;",
    PKMODEL = "ncmt = 1"
  )
for(blk in names(body)) {
    expect_error(
      mcode("lincmt-conflict", sprintf('
      $PARAM K10 = 0.1
      $CMT A
      $%s
      %s
      $LINCMT
      ', blk, body[[blk]]), compile = FALSE, quiet = TRUE),
      regexp = paste0("can't be used with \\$", blk),
      info = blk
    )
  }
expect_error(
    mcode("lincmt-conflict2", '
    $PARAM K10 = 0.1
    $CMT A
    $LINCMT
    $ODE dxdt_A = 0;
    ', compile = FALSE, quiet = TRUE),
    regexp = "can't be used with"
  )
