library(testthat)
library(mrgsolve)
library(dplyr)

context("test-k2ode")

test_that("k2ode_symbols finds single-digit and elimination symbols", {
  k <- mrgsolve:::k2ode_symbols(c("CL", "K12", "K21", "K10", "KA", "V"), 3)
  expect_equal(k$symbol, c("K10", "K12", "K21"))
  expect_equal(k$from, c(1, 1, 2))
  expect_equal(k$to, c(0, 2, 1))
})

test_that("k2ode_symbols accepts underscore form for any n", {
  k <- mrgsolve:::k2ode_symbols(c("K1_2", "K2_0"), 3)
  expect_equal(k$from, c(1, 2))
  expect_equal(k$to, c(2, 0))
  k <- mrgsolve:::k2ode_symbols(c("K1_12", "K12_2", "K10_0", "K12_13"), 13)
  expect_equal(sort(k$symbol), sort(c("K1_12", "K12_2", "K10_0", "K12_13")))
  expect_equal(k$from[k$symbol == "K1_12"], 1)
  expect_equal(k$to[k$symbol == "K1_12"], 12)
  expect_equal(k$from[k$symbol == "K12_2"], 12)
  expect_equal(k$to[k$symbol == "K10_0"], 0)
})

test_that("k2ode_symbols errors on ambiguous names when n >= 10", {
  expect_error(
    mrgsolve:::k2ode_symbols(c("K122", "K1_2"), 12),
    regexp = "Ambiguous"
  )
  expect_error(
    mrgsolve:::k2ode_symbols(c("K12", "K1_2"), 10),
    regexp = "Ambiguous"
  )
})

test_that("k2ode_symbols validates indices", {
  expect_error(mrgsolve:::k2ode_symbols(c("K12", "K15"), 3), regexp = "K15")
  expect_error(mrgsolve:::k2ode_symbols(c("K11"), 3), regexp = "K11")
  expect_error(mrgsolve:::k2ode_symbols(c("K1_01"), 3), regexp = "K1_01")
  expect_error(mrgsolve:::k2ode_symbols(c("K0_1"), 3), regexp = "K0_1")
  expect_error(mrgsolve:::k2ode_symbols(c("CL", "V"), 3), regexp = "No rate")
  expect_error(mrgsolve:::k2ode_symbols("K123", 4), regexp = "interpret")
})

test_that("k2ode_equations generates inflow minus outflow", {
  k <- mrgsolve:::k2ode_symbols(c("K12", "K21", "K10"), 2)
  ode <- mrgsolve:::k2ode_equations(c("CENT", "PERIPH"), k)
  expect_equal(ode[1], "dxdt_CENT = K21*PERIPH - (K10 + K12)*CENT;")
  expect_equal(ode[2], "dxdt_PERIPH = K12*CENT - (K21)*PERIPH;")
  # a compartment with no flows
  ode <- mrgsolve:::k2ode_equations(c("A", "B", "C"),
                             mrgsolve:::k2ode_symbols("K12", 3))
  expect_equal(ode[3], "dxdt_C = 0;")
  expect_equal(ode[1], "dxdt_A = -(K12)*A;")
})

test_that("k2ode requires compartments", {
  expect_error(
    suppressWarnings(
      mcode("k2ode-nocmt", "$PLUGIN k2ode\n$MAIN\ndouble K12 = 1;", 
            compile = FALSE, quiet = TRUE)
    ),
    regexp = "requires compartments"
  )
})

test_that("k2ode can't be used with $PKMODEL", {
  expect_error(
    mcode("k2ode-pkmodel", '
    $PARAM CL = 1, V = 20
    $PLUGIN k2ode
    $PKMODEL ncmt = 1
    $MAIN
    double K10 = CL/V;
    ', compile = FALSE, quiet = TRUE),
    regexp = "can't be used with"
  )
})

test_that("k2ode is recorded in the model plugins and $ODE is optional", {
  mod <- mcode("k2ode-plugin", '
  $CMT A
  $PLUGIN k2ode
  $MAIN
  double K10 = 0.1;
  ', compile = FALSE, quiet = TRUE)
  expect_true("k2ode" %in% mod@plugin)
})

test_that("K specification matches the closed-form model", {
  skip_if_not(exists("mcode"))
  # DEPOT -> CENT <-> PERIPH; KA is a K symbol (K12) for the depot
  code <- '
  $PARAM CL = 1, V2 = 20, Q = 2, V3 = 30, KA = 1
  $CMT DEPOT CENT PERIPH
  $PLUGIN k2ode
  $MAIN
  double K12 = KA;
  double K20 = CL/V2;
  double K23 = Q/V2;
  double K32 = Q/V3;
  '
  mod <- mcode("k2ode-2cmt", code, quiet = TRUE)
  ref <- mcode("k2ode-ref", '
  $PARAM CL = 1, V2 = 20, Q = 2, V3 = 30, KA = 1
  $PKMODEL ncmt = 2, depot = TRUE, cmt = "DEPOT CENT PERIPH"
  ', quiet = TRUE)

  dose <- ev(amt = 100, cmt = 1)
  out <- mrgsim(mod, dose, end = 48, delta = 1, rtol = 1e-10, atol = 1e-12)
  ans <- mrgsim(ref, dose, end = 48, delta = 1)
  expect_equal(as.data.frame(out)$CENT, as.data.frame(ans)$CENT, tolerance = 1e-6)
  expect_equal(as.data.frame(out)$PERIPH, as.data.frame(ans)$PERIPH,
               tolerance = 1e-6)

  # infusion
  dose <- ev(amt = 100, cmt = 2, rate = 20)
  out <- mrgsim(mod, dose, end = 48, delta = 1, rtol = 1e-10, atol = 1e-12)
  ans <- mrgsim(ref, dose, end = 48, delta = 1)
  expect_equal(as.data.frame(out)$CENT, as.data.frame(ans)$CENT, tolerance = 1e-6)

  # other solvers
  for(s in c("tsit", "vern")) {
    out <- mrgsim(update(mod, solver = s), ev(amt = 100, cmt = 1), end = 48,
                  delta = 1, rtol = 1e-10, atol = 1e-12)
    ans <- mrgsim(ref, ev(amt = 100, cmt = 1), end = 48, delta = 1)
    expect_equal(as.data.frame(out)$CENT, as.data.frame(ans)$CENT,
                 tolerance = 1e-6)
  }
})

test_that("K specification with 12 compartments uses underscore names", {
  cmt <- paste0("C", 1:12)
  code <- paste0(
    "$CMT ", paste(cmt, collapse = " "), "\n",
    "$PLUGIN k2ode\n",
    "$MAIN\n",
    "double K1_12 = 0.1;\n",
    "double K12_1 = 0.2;\n",
    "double K12_0 = 0.3;\n",
    "double K1_2 = 0.4;\n"
  )
  mod <- mcode("k2ode-12", code, quiet = TRUE)
  out <- mrgsim(mod, ev(amt = 100, cmt = 1), end = 10, delta = 1)
  expect_s4_class(out, "mrgsims")
  # mass leaves from C12 only; total of the 12 amounts is non-increasing
  df <- as.data.frame(out)
  df <- df[df$time > 0, ]
  tot <- rowSums(as.matrix(df[, cmt]))
  expect_true(all(diff(tot) <= 1e-8))
  expect_true(tot[length(tot)] < tot[1])
})

test_that("rate constants are found from the variables mread found", {
  # comments and strings are not searched; K9_9 would be out of range
  expect_silent(
    mcode("k2ode-comment", '
    $CMT A B
    $PLUGIN k2ode
    $MAIN
    // K9_9 is not a rate constant
    double K12 = 1; 
    ', compile = FALSE, quiet = TRUE)
  )
  # #define and $GLOBAL are found
  mod <- mcode("k2ode-define", '
  $CMT A
  $PLUGIN k2ode
  $GLOBAL
  #define K10 0.3
  ', quiet = TRUE)
  out <- mrgsim(mod, ev(amt = 100), end = 10, delta = 2, rtol = 1e-10, 
                atol = 1e-12)
  df <- as.data.frame(out)
  df <- df[df$time > 0, ]
  expect_equal(df$A, 100 * exp(-0.3 * df$time), tolerance = 1e-6)
})

test_that("rate constants defined after the generated equations are an error", {
  expect_error(
    mcode("k2ode-late", '
    $CMT A B
    $PARAM K12 = 1
    $PLUGIN k2ode
    $ODE
    double K20 = 0.1;
    ', compile = FALSE, quiet = TRUE),
    regexp = "K20"
  )
})

test_that("user code in $ODE follows the generated equations", {
  code <- '
  $PARAM K12 = 0.5, K20 = 0.2, KE = 0.1
  $CMT A B EFFECT
  $PLUGIN k2ode
  $ODE
  dxdt_B += 0;
  dxdt_EFFECT = KE*(B - EFFECT);
  '
  mod <- mcode("k2ode-user", code, quiet = TRUE)
  ref <- mcode("k2ode-user-ref", '
  $PARAM K12 = 0.5, K20 = 0.2, KE = 0.1
  $CMT A B EFFECT
  $ODE
  dxdt_A = -K12*A;
  dxdt_B = K12*A - K20*B;
  dxdt_EFFECT = KE*(B - EFFECT);
  ', quiet = TRUE)
  dose <- ev(amt = 100)
  out <- mrgsim(mod, dose, end = 24, delta = 1, rtol = 1e-10, atol = 1e-12)
  ans <- mrgsim(ref, dose, end = 24, delta = 1, rtol = 1e-10, atol = 1e-12)
  expect_equal(as.data.frame(out), as.data.frame(ans), tolerance = 1e-8)
})

test_that("user code can override a generated equation", {
  mod <- mcode("k2ode-override", '
  $PARAM K12 = 0.5
  $CMT A B
  $PLUGIN k2ode
  $ODE
  dxdt_B = 0;
  ', quiet = TRUE)
  out <- mrgsim(mod, ev(amt = 100), end = 5, delta = 1)
  expect_true(all(as.data.frame(out)$B == 0))
})

test_that("AUC compartment added after the generated equations", {
  # 1-cmt IV bolus: AUC(0,t) = dose/CL * (1 - exp(-k*t)), where C = A/V
  mod <- mcode("k2ode-auc", '
  $PARAM CL = 2, V = 10
  $CMT CENT AUC
  $MAIN
  double K10 = CL/V;
  $PLUGIN k2ode
  $ODE
  dxdt_AUC = CENT/V;
  ', quiet = TRUE)
  out <- mrgsim(mod, ev(amt = 100), end = 24, delta = 4, rtol = 1e-10, atol = 1e-12)
  df <- as.data.frame(out)
  df <- df[df$time > 0, ]
  expect_equal(df$AUC, 100 / 2 * (1 - exp(-0.2 * df$time)), tolerance = 1e-6)
})
