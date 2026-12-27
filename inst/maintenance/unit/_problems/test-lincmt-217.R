# Extracted from test-lincmt.R:217

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
context("test-lincmt")

# test -------------------------------------------------------------------------
cmt <- paste0("C", 1:12)
code <- paste0(
    "$CMT ", paste(cmt, collapse = " "), "\n",
    "$MAIN\n",
    "double K1T12 = 0.1;\n",
    "double K12T1 = 0.2;\n",
    "double K12T0 = 0.3;\n",
    "double K1T2 = 0.4;\n",
    "$LINCMT\n"
  )
mod <- mcode("lincmt-12", code, quiet = TRUE)
out <- mrgsim(mod, ev(amt = 100, cmt = 1), end = 10, delta = 1)
expect_s4_class(out, "mrgsims")
k <- sqrt(0.1 * 0.2)
expect_equal(tail(out$C1, 1), 100 * exp(-5) * cosh(10 * k))
expect_equal(tail(out$C12, 1), 100 * exp(-5) * 0.1 * sinh(10 * k) / k)
df <- as.data.frame(out)
df <- df[df$time > 0, ]
tot <- rowSums(as.matrix(df[, cmt]))
expect_true(all(diff(tot) <= 1e-8))
expect_true(tot[length(tot)] < tot[1])
