# Extracted from test-modlib.R:188

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
Sys.setenv(R_TESTS="")
options("mrgsolve_mread_quiet"=TRUE)
context("test-modlib models")

# test -------------------------------------------------------------------------
skip_if(
    Sys.getenv("_MRGSOLVE_SKIP_MODLIB_BUILD_") == "yes",
    message = "skipping modlib builds"
  )
expm <- mread("pk2expm", modlib())
cf <- mread("pk2", modlib())
expect_equal(param(expm), param(cf))
expect_equal(cmt(expm), c("EV", "CENT", "PERIPH", "AUC"))
