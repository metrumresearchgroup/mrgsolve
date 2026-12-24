library(testthat)
library(mrgsolve)
library(dplyr)

context("test-lincmt")

test_that("lincmt_symbols finds single-digit and elimination symbols", {
  k <- mrgsolve:::lincmt_symbols(c("CL", "K12", "K21", "K10", "KA", "V"), 3)
  expect_equal(k$symbol, c("K10", "K12", "K21"))
  expect_equal(k$from, c(1, 1, 2))
  expect_equal(k$to, c(0, 2, 1))
})

test_that("lincmt_symbols accepts the T separator for any n", {
  k <- mrgsolve:::lincmt_symbols(c("K1T2", "K2T0"), 3)
  expect_equal(k$from, c(1, 2))
  expect_equal(k$to, c(2, 0))
  k <- mrgsolve:::lincmt_symbols(c("K1T12", "K12T1", "K10T0", "K12T13"), 13)
  expect_equal(sort(k$symbol), sort(c("K1T12", "K12T1", "K10T0", "K12T13")))
  expect_equal(k$from[k$symbol == "K1T12"], 1)
  expect_equal(k$to[k$symbol == "K1T12"], 12)
  expect_equal(k$from[k$symbol == "K12T1"], 12)
  expect_equal(k$to[k$symbol == "K10T0"], 0)
})

test_that("lincmt_symbols reads unseparated names by range", {
  # K12 can only be 1 to 2, even with 12 compartments
  k <- mrgsolve:::lincmt_symbols(c("K12", "K10"), 12)
  expect_equal(k$from, c(1, 1))
  expect_equal(k$to, c(0, 2))
  # 1T22 is out of range
  k <- mrgsolve:::lincmt_symbols("K122", 12)
  expect_equal(c(k$from, k$to), c(12, 2))
  # K100 is 10T0; 1T00 has a leading zero
  k <- mrgsolve:::lincmt_symbols("K100", 12)
  expect_equal(c(k$from, k$to), c(10, 0))
})

test_that("lincmt_symbols errors on ambiguous names", {
  expect_error(
    mrgsolve:::lincmt_symbols(c("K111", "K1T2"), 11),
    regexp = "ambiguous.*K1T11 or K11T1"
  )
  # K111 is not ambiguous when 11 is out of range for one of the readings
  k <- mrgsolve:::lincmt_symbols("K111", 10)
  expect_equal(c(k$from, k$to), c(1, 0))
})

test_that("the output is compartment n + 1", {
  k <- mrgsolve:::lincmt_symbols(c("K13", "K21"), 2)
  expect_equal(k$to, c(0, 1))
  k <- mrgsolve:::lincmt_symbols(c("K1T10", "K910"), 9)
  expect_equal(k$to, c(0, 0))
  expect_equal(k$from[k$symbol == "K910"], 9)
  expect_error(mrgsolve:::lincmt_symbols(c("K13", "K10"), 2), "K10: defines the same flow as K13")
  # the output can't be a source
  expect_error(mrgsolve:::lincmt_symbols("K31", 2), "K31")
  # K13 is a transfer with 3 compartments
  k <- mrgsolve:::lincmt_symbols("K13", 3)
  expect_equal(k$to, 3)
})

test_that("lincmt_symbols validates indices", {
  expect_error(mrgsolve:::lincmt_symbols(c("K12", "K15"), 3), regexp = "K15")
  expect_error(mrgsolve:::lincmt_symbols(c("K11"), 3), regexp = "K11")
  expect_error(mrgsolve:::lincmt_symbols(c("K1T01"), 3), regexp = "K1T01")
  expect_error(mrgsolve:::lincmt_symbols(c("K0T1"), 3), regexp = "K0T1")
  expect_error(mrgsolve:::lincmt_symbols(c("K01"), 3), regexp = "K01")
  expect_error(mrgsolve:::lincmt_symbols(c("CL", "V"), 3), regexp = "No rate")
  expect_error(mrgsolve:::lincmt_symbols("K123", 4), regexp = "interpret")
})

test_that("lincmt_equations generates inflow minus outflow", {
  k <- mrgsolve:::lincmt_symbols(c("K12", "K21", "K10"), 2)
  ode <- mrgsolve:::lincmt_equations(c("CENT", "PERIPH"), k)
  expect_equal(ode[1], "dxdt_CENT = K21*PERIPH - (K10 + K12)*CENT;")
  expect_equal(ode[2], "dxdt_PERIPH = K12*CENT - K21*PERIPH;")
  # a compartment with no flows
  ode <- mrgsolve:::lincmt_equations(c("A", "B", "C"),
                             mrgsolve:::lincmt_symbols("K12", 3))
  expect_equal(ode[3], "dxdt_C = 0;")
  expect_equal(ode[1], "dxdt_A = -K12*A;")
})

test_that("lincmt requires compartments", {
  expect_error(
    suppressWarnings(
      mcode("lincmt-nocmt", "$LINCMT\n$MAIN\ndouble K12 = 1;", 
            compile = FALSE, quiet = TRUE)
    ),
    regexp = "requires compartments"
  )
})

test_that("lincmt can't be used with $PKMODEL", {
  expect_error(
    mcode("lincmt-pkmodel", '
    $PARAM CL = 1, V = 20
    $CMT A
    $LINCMT
    $PKMODEL ncmt = 1
    $MAIN
    double K10 = CL/V;
    ', compile = FALSE, quiet = TRUE),
    regexp = "can't be used with \\$PKMODEL"
  )
})

test_that("lincmt can't be used with $ODE, $DES, or $PRED", {
  for(blk in c("ODE", "DES", "PRED")) {
    expect_error(
      mcode("lincmt-conflict", sprintf('
      $PARAM K10 = 0.1
      $CMT A
      $%s
      dxdt_A = 0;
      $LINCMT
      ', blk), compile = FALSE, quiet = TRUE),
      regexp = paste0("can't be used with \\$", blk),
      info = blk
    )
  }
  # either order
  expect_error(
    mcode("lincmt-conflict2", '
    $PARAM K10 = 0.1
    $CMT A
    $LINCMT
    $ODE dxdt_A = 0;
    ', compile = FALSE, quiet = TRUE),
    regexp = "can't be used with"
  )
})

test_that("only one $LINCMT block is allowed", {
  expect_error(
    mcode("lincmt-dup", '
    $PARAM K10 = 0.1
    $CMT A
    $LINCMT
    $LINCMT
    ', compile = FALSE, quiet = TRUE),
    regexp = "only one is allowed"
  )
})

test_that("$PLUGIN lincmt points to $LINCMT", {
  expect_error(
    mcode("lincmt-plugin-old", "$PLUGIN lincmt\n$CMT A\n$MAIN double K10 = 1;",
          compile = FALSE, quiet = TRUE),
    regexp = "\\$LINCMT"
  )
})

test_that("$LINCMT is recorded with the generated equations and its body is optional", {
  mod <- mcode("lincmt-block", '
  $CMT A
  $MAIN
  double K10 = 0.1;
  $LINCMT
  ', compile = FALSE, quiet = TRUE)
  expect_equal(mod$lincmt, "dxdt_A = -K10*A;")
  expect_equal(mod@advan, 5)
  expect_false("lincmt" %in% mod@plugin)
  # an empty block at the end of the file and a comment-only block
  mod <- mcode("lincmt-block2", '
  $CMT A
  $MAIN
  double K10 = 0.1;
  $LINCMT // nothing to add
  $TABLE capture X = 1;
  ', compile = FALSE, quiet = TRUE)
  expect_equal(mod$lincmt, "dxdt_A = -K10*A;")
})

test_that("K specification matches the closed-form model", {
  skip_if_not(exists("mcode"))
  # DEPOT -> CENT <-> PERIPH; KA is a K symbol (K12) for the depot
  code <- '
  $PARAM CL = 1, V2 = 20, Q = 2, V3 = 30, KA = 1
  $CMT DEPOT CENT PERIPH
  $MAIN
  double K12 = KA;
  double K20 = CL/V2;
  double K23 = Q/V2;
  double K32 = Q/V3;
  $LINCMT
  '
  mod <- mcode("lincmt-2cmt", code, quiet = TRUE)
  ref <- mcode("lincmt-ref", '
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

test_that("K specification with 12 compartments uses T names", {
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
  # mass leaves from C12 only; total of the 12 amounts is non-increasing
  df <- as.data.frame(out)
  df <- df[df$time > 0, ]
  tot <- rowSums(as.matrix(df[, cmt]))
  expect_true(all(diff(tot) <= 1e-8))
  expect_true(tot[length(tot)] < tot[1])
})

test_that("rate constants are found from the variables mread found", {
  # comments and strings are not searched; K9T9 would be out of range
  expect_silent(
    mcode("lincmt-comment", '
    $CMT A B
    $MAIN
    // K9T9 is not a rate constant
    double K12 = 1; 
    $LINCMT
    ', compile = FALSE, quiet = TRUE)
  )
  # #define and $GLOBAL are found
  mod <- mcode("lincmt-define", '
  $CMT A
  $GLOBAL
  #define K10 0.3
  $LINCMT
  ', quiet = TRUE)
  out <- mrgsim(mod, ev(amt = 100), end = 10, delta = 2, rtol = 1e-10, 
                atol = 1e-12)
  df <- as.data.frame(out)
  df <- df[df$time > 0, ]
  expect_equal(df$A, 100 * exp(-0.3 * df$time), tolerance = 1e-6)
})

test_that("rate constants defined after the generated equations are an error", {
  expect_error(
    mcode("lincmt-late", '
    $CMT A B
    $PARAM K12 = 1
    $LINCMT
    double K20 = 0.1;
    ', compile = FALSE, quiet = TRUE),
    regexp = "K20"
  )
})

test_that("user code in $ODE follows the generated equations", {
  code <- '
  $PARAM K12 = 0.5, K20 = 0.2, KE = 0.1
  $CMT A B EFFECT
  $LINCMT
  dxdt_B += 0;
  dxdt_EFFECT = KE*(B - EFFECT);
  '
  mod <- mcode("lincmt-user", code, quiet = TRUE)
  ref <- mcode("lincmt-user-ref", '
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
  mod <- mcode("lincmt-override", '
  $PARAM K12 = 0.5
  $CMT A B
  $LINCMT
  dxdt_B = 0;
  ', quiet = TRUE)
  out <- mrgsim(mod, ev(amt = 100), end = 5, delta = 1)
  expect_true(all(as.data.frame(out)$B == 0))
})

test_that("AUC compartment added after the generated equations", {
  # 1-cmt IV bolus: AUC(0,t) = dose/CL * (1 - exp(-k*t)), where C = A/V
  mod <- mcode("lincmt-auc", '
  $PARAM CL = 2, V = 10
  $CMT CENT AUC
  $MAIN
  double K10 = CL/V;
  $LINCMT
  dxdt_AUC = CENT/V;
  ', quiet = TRUE)
  out <- mrgsim(mod, ev(amt = 100), end = 24, delta = 4, rtol = 1e-10, atol = 1e-12)
  df <- as.data.frame(out)
  df <- df[df$time > 0, ]
  expect_equal(df$AUC, 100 / 2 * (1 - exp(-0.2 * df$time)), tolerance = 1e-6)
})

test_that("lincmt_parse flags problem names with a message", {
  x <- mrgsolve:::lincmt_parse(
    c("CL", "K1", "K12", "K1T2", "K123", "K01", "K1T01", "K99", "K12", NA), 3
  )
  # CL, K1 and NA are not candidates; the repeated K12 is dropped
  expect_equal(x$symbol, c("K12", "K1T2", "K123", "K01", "K1T01", "K99"))
  expect_equal(x$message[1], "")
  expect_match(x$message[2], "same flow as K12")
  expect_true(all(nzchar(x$message[-1])))
  expect_equal(x$from[x$symbol == "K123"], -1)
  y <- mrgsolve:::lincmt_parse(c("K111", "K1T12", "K10T0"), 12)
  expect_match(y$message[1], "ambiguous")
  expect_equal(y$message[-1], c("", ""))
  expect_equal(y$to[3], 0)
  z <- mrgsolve:::lincmt_parse(character(0), 3)
  expect_equal(nrow(z), 0)
})

test_that("lincmt_symbols errors when two names define the same flow", {
  expect_error(
    mrgsolve:::lincmt_symbols(c("K12", "K1T2"), 3), regexp = "same flow"
  )
})

# Matrix exponential (the default solver) against lsoda ----

code_expm <- '
$PARAM CL = 1, V = 20, KA = 1, Q = 2, V2 = 40
$CMT GUT CENT PERIPH
$MAIN
double K12 = KA;
double K20 = CL/V;
double K23 = Q/V;
double K32 = Q/V2;
$TABLE double CP = CENT/V;
$CAPTURE CP
'

test_that("lincmt matches lsoda for bolus, infusion, and addl", {
  mod_ode <- mcode("lincmt-ode", paste(code_expm, "$LINCMT"), 
                   solver = "lsoda", rtol = 1e-10, atol = 1e-12)
  mod_exp <- mcode("lincmt-expm", paste(code_expm, "$LINCMT"))
  expect_equal(mod_exp@advan, 5)
  e <- ev(amt = 100, cmt = 1, addl = 3, ii = 12) + 
    ev(amt = 50, cmt = 2, rate = 10, time = 30)
  a <- mrgsim(mod_ode, e, end = 96, delta = 0.5)
  b <- mrgsim(mod_exp, e, end = 96, delta = 0.5)
  expect_equal(as.data.frame(b), as.data.frame(a), tolerance = 1e-6)
})

test_that("lincmt handles steady state and parameters that differ by ID", {
  mod_ode <- mcode("lincmt-ode2", paste(code_expm, "$LINCMT"), 
                   solver = "lsoda", rtol = 1e-10, atol = 1e-12)
  mod_exp <- mcode("lincmt-expm2", paste(code_expm, "$LINCMT"))
  e <- ev(amt = 100, ii = 12, ss = 1, addl = 2, cmt = 1)
  a <- mrgsim(mod_ode, e, end = 48)
  b <- mrgsim(mod_exp, e, end = 48)
  expect_equal(as.data.frame(b), as.data.frame(a), tolerance = 1e-5)
  d <- data.frame(ID = 1:3, time = 0, amt = 100, cmt = 1, CL = c(0.5, 1, 2))
  a <- mrgsim_d(mod_ode, d, end = 48)
  b <- mrgsim_d(mod_exp, d, end = 48)
  expect_equal(as.data.frame(b), as.data.frame(a), tolerance = 1e-6)
})

test_that("lincmt handles covariates that change over time", {
  mod_ode <- mcode("lincmt-ode3", paste(code_expm, "$LINCMT"), 
                   solver = "lsoda", rtol = 1e-10, atol = 1e-12)
  mod_exp <- mcode("lincmt-expm3", paste(code_expm, "$LINCMT"))
  # CL changes at times that fall between and on observation times, 
  # during an infusion, and across a repeated dose
  d <- data.frame(
    ID = 1, time = c(0, 6, 6, 10, 20, 30, 41), 
    amt = c(100, 0, 50, 0, 0, 0, 0), cmt = c(1, 1, 2, 1, 1, 1, 1),
    rate = c(0, 0, 10, 0, 0, 0, 0), addl = c(2, 0, 0, 0, 0, 0, 0), 
    ii = c(24, 0, 0, 0, 0, 0, 0), evid = c(1, 0, 1, 0, 0, 0, 0),
    CL = c(1, 1, 1, 3, 0.5, 2, 4)
  )
  a <- mrgsim_d(mod_ode, d, end = 72, delta = 0.7, add = c(10, 20, 30, 41))
  b <- mrgsim_d(mod_exp, d, end = 72, delta = 0.7, add = c(10, 20, 30, 41))
  expect_equal(as.data.frame(b), as.data.frame(a), tolerance = 1e-6)
  # and the covariate must matter
  d$CL <- 1
  c <- mrgsim_d(mod_exp, d, end = 72, delta = 0.7, add = c(10, 20, 30, 41))
  expect_gt(max(abs(c$CP - b$CP)), 0.1)
})

test_that("lincmt works with an AUC compartment defined in $ODE", {
  code <- sub("\\$CMT GUT CENT PERIPH", "$CMT GUT CENT PERIPH AUC", code_expm)
  code <- paste(code, "$LINCMT dxdt_AUC = CENT/V;")
  mod <- mcode("lincmt-auc", code)
  expect_equal(mod@advan, 5)
  e <- ev(amt = 100, cmt = 1)
  out <- mrgsim(mod, e, end = 3000, delta = 5)
  # AUC to infinity for an oral dose is F*Dose/CL
  expect_equal(out$AUC[nrow(out)], 100/1, tolerance = 1e-5)
  ref <- mcode("lincmt-auc-ref", code, solver = "lsoda", rtol = 1e-10, atol = 1e-12)
  expect_equal(as.data.frame(out), 
               as.data.frame(mrgsim(ref, e, end = 3000, delta = 5)), 
               tolerance = 1e-6)
})

test_that("lincmt works with steady state when AUC is held with SS_ADVANCE", {
  code <- sub("\\$CMT GUT CENT PERIPH", "$CMT GUT CENT PERIPH AUC", code_expm)
  code <- paste(code, "$LINCMT dxdt_AUC = SS_ADVANCE ? 0.0 : CENT/V;")
  mod <- mcode("lincmt-ssauc", code)
  ref <- mcode("lincmt-ssauc-ref", code, solver = "lsoda", rtol = 1e-10, atol = 1e-12)
  e <- ev(amt = 100, cmt = 1, ii = 12, ss = 1, addl = 3)
  expect_silent(a <- mrgsim(ref, e, end = 48))
  expect_silent(b <- mrgsim(mod, e, end = 48))
  expect_equal(as.data.frame(b), as.data.frame(a), tolerance = 1e-6)
  # AUC starts at zero after the steady-state advance
  expect_equal(b$AUC[1], 0)
  expect_gt(b$AUC[nrow(b)], 0)
})

# Many records per ID so the matrix is decomposed; the decomposition must be 
# skipped or must stay accurate for each of these matrices
test_that("lincmt is accurate for defective, complex, singular, and stiff systems", {
  cases <- list(
    defective = "$CMT A B\n$MAIN double K12 = 0.3; double K20 = 0.3;",
    transit = "$CMT A B C D\n$MAIN double K12 = 1; double K23 = 1; double K34 = 1; double K40 = 0.5;",
    loop = "$CMT A B C\n$MAIN double K12 = 2; double K23 = 2; double K31 = 2; double K10 = 0.1;",
    closed = "$CMT A B\n$MAIN double K12 = 0.5; double K21 = 0.2;",
    stiff = "$CMT A B C\n$MAIN double K12 = 1000; double K21 = 900; double K23 = 0.01; double K30 = 0.02;"
  )
  e <- ev(amt = 100, cmt = 1) + ev(amt = 30, cmt = 2, rate = 5, time = 20)
  for(i in seq_along(cases)) {
    a <- mcode(paste0("k2e-edge-a", i), paste(cases[[i]], "\n$LINCMT"), 
               solver = "lsoda", rtol = 1e-11, atol = 1e-13)
    b <- mcode(paste0("k2e-edge-b", i), paste(cases[[i]], "\n$LINCMT"))
    x <- as.matrix(mrgsim(a, e, end = 100, delta = 0.37))
    y <- as.matrix(mrgsim(b, e, end = 100, delta = 0.37))
    expect_equal(y, x, tolerance = 1e-7, info = names(cases)[i])
  }
})

test_that("lincmt notices a matrix that changes after it was decomposed", {
  mod_ode <- mcode("lincmt-chg-a", paste(code_expm, "$LINCMT"), 
                   solver = "lsoda", rtol = 1e-10, atol = 1e-12)
  mod_exp <- mcode("lincmt-chg-b", paste(code_expm, "$LINCMT"))
  # 40 records at CL = 1, then CL changes, then 40 more
  d <- data.frame(ID = 1, time = c(0, seq(1, 80, by = 1)), evid = c(1, rep(0, 80)),
                  amt = c(100, rep(0, 80)), cmt = 1, CL = rep(c(1, 4), each = 41)[1:81])
  a <- mrgsim_d(mod_ode, d); b <- mrgsim_d(mod_exp, d)
  expect_equal(as.data.frame(b), as.data.frame(a), tolerance = 1e-6)
})

# Dosing and steady-state variations; each is compared with lsoda ----

k2_pair <- function(name, code) {
  list(
    ode = mcode(paste0(name, "-ode"), paste(code, "$LINCMT"), 
                solver = "lsoda", rtol = 1e-10, atol = 1e-12),
    expm = mcode(paste0(name, "-expm"), paste(code, "$LINCMT"))
  )
}

k2_same <- function(pair, data, tolerance = 1e-6, ...) {
  sim <- if(inherits(data, "ev")) mrgsim_e else mrgsim_d
  a <- as.data.frame(sim(pair$ode, data, ...))
  b <- as.data.frame(sim(pair$expm, data, ...))
  expect_equal(b, a, tolerance = tolerance)
  invisible(b)
}

test_that("lincmt steady state with infusions", {
  pair <- k2_pair("k2e-ssinf", code_expm)
  # infusion shorter than the interval, into the depot and central
  e <- ev(amt = 100, rate = 25, cmt = 1, ii = 12, ss = 1, addl = 2)
  k2_same(pair, e, end = 60, delta = 0.5)
  e <- ev(amt = 100, rate = 25, cmt = 2, ii = 12, ss = 1, addl = 2)
  k2_same(pair, e, end = 60, delta = 0.5)
  # infusion longer than the interval: overlapping infusions at steady state
  e <- ev(amt = 100, rate = 100/15, cmt = 2, ii = 12, ss = 1, addl = 2)
  k2_same(pair, e, end = 60, delta = 0.5)
  # duration is exactly the interval
  e <- ev(amt = 100, rate = 100/12, cmt = 2, ii = 12, ss = 1, addl = 2)
  k2_same(pair, e, end = 60, delta = 0.5)
  # constant infusion to steady state (ii = 0, ss = 1, rate only)
  e <- ev(amt = 0, rate = 5, cmt = 2, ss = 1, ii = 0)
  k2_same(pair, e, end = 24, delta = 1)
})

test_that("lincmt with rate > 0 and amt = 0", {
  pair <- k2_pair("k2e-amt0", code_expm)
  # not allowed without ss, for either solver
  e <- ev(amt = 0, rate = 100, cmt = 2)
  expect_error(mrgsim_e(pair$ode, e), "positive amt")
  expect_error(mrgsim_e(pair$expm, e), "positive amt")
  # with ss = 1 the system starts at the steady state of a constant infusion: 
  # rate/k20 = 100/(CL/V) = 2000 in the central compartment at time 0; the 
  # infusion does not continue after that
  e <- ev(amt = 0, rate = 100, cmt = 2, ss = 1, ii = 0)
  out <- k2_same(pair, e, end = 6, delta = 2)
  expect_equal(max(out$CENT), 2000, tolerance = 1e-6)
  expect_equal(out$CENT[out$time == 0 & out$CENT > 0], 2000, tolerance = 1e-6)
  expect_lt(out$CENT[out$time == 2], 2000)
  e <- ev(amt = 0, rate = 100, cmt = 2, ss = 1, ii = 12)
  k2_same(pair, e, end = 6, delta = 2)
  e <- ev(amt = 0, rate = 100, cmt = 1, ss = 1, ii = 0)
  k2_same(pair, e, end = 6, delta = 2)
})

test_that("lincmt steady state with ss = 2 and a steady state dose mid-run", {
  pair <- k2_pair("k2e-ss2", code_expm)
  e <- ev(amt = 100, cmt = 1, ii = 12, addl = 2) + 
    ev(amt = 50, cmt = 1, ii = 12, ss = 2, time = 6, addl = 2)
  k2_same(pair, e, end = 72, delta = 0.5)
  e <- ev(amt = 100, cmt = 1, ii = 24, ss = 1, addl = 1) +
    ev(amt = 60, cmt = 2, rate = 20, ii = 24, ss = 1, time = 12, addl = 1)
  k2_same(pair, e, end = 72, delta = 0.5)
})

test_that("lincmt infusions with rate = -1 and -2 (rate and duration in $MAIN)", {
  code <- sub("$TABLE", "R_CENT = 8;\nD_GUT = 4;\n$TABLE", code_expm, fixed = TRUE)
  pair <- k2_pair("k2e-modelrate", code)
  e <- ev(amt = 60, cmt = 2, rate = -1) 
  k2_same(pair, e, end = 48, delta = 0.5)
  e <- ev(amt = 60, cmt = 1, rate = -2, ii = 12, addl = 2, ss = 1)
  k2_same(pair, e, end = 48, delta = 0.5)
})

test_that("lincmt zero rate, zero amount, and overlapping infusions", {
  pair <- k2_pair("k2e-zero", code_expm)
  # rate = 0 is a bolus; amt = 0 does nothing
  d <- data.frame(
    ID = 1, time = c(0, 0, 2, 4, 6, 6), amt = c(100, 0, 0, 50, 40, 0), 
    cmt = c(1, 2, 2, 2, 2, 1), rate = c(0, 0, 0, 0, 10, 0), 
    evid = c(1, 1, 1, 1, 1, 1)
  )
  k2_same(pair, d, end = 48, delta = 0.5)
  # overlapping infusions into one compartment, and into two at once
  e <- ev(amt = 100, cmt = 2, rate = 10) + ev(amt = 100, cmt = 2, rate = 20, time = 3) +
    ev(amt = 50, cmt = 1, rate = 5, time = 4)
  k2_same(pair, e, end = 48, delta = 0.5)
  # infusion that ends exactly on an observation time
  e <- ev(amt = 100, cmt = 2, rate = 20)
  k2_same(pair, e, end = 24, delta = 0.5)
})

test_that("lincmt compartment off, reset, and dose records", {
  pair <- k2_pair("k2e-evid", code_expm)
  d <- data.frame(
    ID = 1, time = c(0, 4, 8, 12, 16, 20, 24), cmt = c(1, -3, -3, 1, 2, 1, 1), 
    evid = c(1, 2, 2, 4, 1, 1, 0), amt = c(100, 0, 0, 80, 40, 30, 0), 
    rate = c(0, 0, 0, 0, 10, 0, 0)
  )
  k2_same(pair, d, end = 48, delta = 0.5)
  d <- data.frame(ID = 1, time = c(0, 10, 12, 20), evid = c(1, 3, 1, 0),
                  amt = c(100, 0, 50, 0), cmt = 1)
  k2_same(pair, d, end = 48, delta = 0.5)
})

test_that("lincmt errors for a model that is not linear", {
  mod <- mcode("lincmt-nonlin", '
$PARAM K12 = 0.5, VM = 2, KM = 5
$CMT A B
$LINCMT dxdt_A -= VM*A/(KM + A);
')
  expect_error(mrgsim(mod, ev(amt = 100), end = 5), regexp = "not linear")
})

test_that("$PKMODEL advan = 5 points to lincmt", {
  expect_error(
    mcode("k2e-advan5", "$PARAM CL = 1\n$PKMODEL advan = 5", compile = FALSE),
    "LINCMT"
  )
})

test_that("lincmt round trips through print and update", {
  mod <- mcode("lincmt-print", paste(code_expm, "$LINCMT"))
  expect_output(print(mod), "expm:")
  expect_equal(solver(mod), "expm")
  expect_equal(update(mod, rtol = 1e-3)@advan, 5)
})

test_that("solver() switches a k2 model between expm and the ODE solvers", {
  e <- ev(amt = 100, cmt = 1, ii = 12, addl = 4)
  ref <- mcode("k2s-ref", paste(code_expm, "$LINCMT"), solver = "lsoda", rtol = 1e-10, atol = 1e-12)
  expect_equal(solver(ref), "lsoda")
  b <- solver(ref, "expm")
  expect_equal(solver(b), "expm")
  expect_equal(b@advan, 5)
  expect_equal(
    as.data.frame(mrgsim(b, e, end = 60, delta = 0.5)),
    as.data.frame(mrgsim(ref, e, end = 60, delta = 0.5)), 
    tolerance = 1e-6
  )
  # and back
  expect_equal(solver(b, "lsoda")@advan, 13)
  expect_equal(solver(b, "tsit")@advan, 54)
  expect_equal(solver(b, "vern")@advan, 76)
  # lincmt defaults to expm, an explicit solver wins (in $SET and in mread args)
  d <- mcode("k2s-def", paste(code_expm, "$LINCMT"))
  expect_equal(solver(d), "expm")
  expect_equal(solver(solver(d, "tsit"), "expm")@advan, 5)
  m <- mcode("k2s-set", paste(code_expm, "$LINCMT\n$SET solver = 'vern'"))
  expect_equal(solver(m), "vern")
  m <- mcode("k2s-arg", paste(code_expm, "$LINCMT"), solver = "lsoda")
  expect_equal(solver(m), "lsoda")
  # $SET can select the ODE solver or expm
  m <- mcode("k2s-set2", paste(code_expm, "$LINCMT\n$SET solver = 'expm'"))
  expect_equal(solver(m), "expm")
  # a model not written with the rate constants can't be set to expm
  expect_error(solver(house(), "expm"), "LINCMT")
  expect_error(update(house(), solver = "expm"), "LINCMT")
})

test_that("an expm model survives mwrite and mread", {
  mod <- mcode("k2s-write", paste(code_expm, "$LINCMT"), solver = "expm")
  file <- tempfile(fileext = ".cpp")
  tmp <- tempdir()
  mwrite_cpp(mod, file)
  back <- mread(basename(file), dirname(file), quiet = TRUE, soloc = tmp)
  expect_equal(solver(back), "expm")
})

test_that("lincmt works with rate constants defined as parenthesized macros", {
  code <- '
$GLOBAL
#define K12 (0.1 + 0.2)
$CMT CENT PERIPH
$LINCMT
'
  mod <- mcode("k2-macro", code, quiet = TRUE)
  out <- mrgsim(mod, ev(amt = 100), end = 1, delta = 1)
  # total mass is conserved with no elimination
  expect_equal(out$CENT[3] + out$PERIPH[3], 100, tolerance = 1e-5)
  expect_equal(out$CENT[3], 100 * exp(-0.3), tolerance = 1e-5)
})

test_that("lincmt re-probes the matrix for a new ID and within an ID", {
  code <- '
$PARAM Q = 1
$CMT CENT PERIPH
$MAIN
double K12 = Q/31;
double K21 = Q/38;
$LINCMT
'
  mod <- mcode("k2-reprobe", code, quiet = TRUE)
  ref <- solver(mod, "lsoda")
  idata <- data.frame(ID = 1:2, Q = c(1, 10))
  run <- function(m, i) {
    as.data.frame(mrgsim(m, ev(amt = 100, ID = i$ID), idata = i, end = 8, 
                         delta = 1, rtol = 1e-11, atol = 1e-13))
  }
  for(i in list(idata, idata[2:1, ])) {
    expect_equal(run(mod, i)$CENT, run(ref, i)$CENT, tolerance = 1e-6)
  }
  d <- data.frame(ID = 1, time = c(0, 4, 8), evid = c(1, 0, 0), amt = c(100, 0, 0),
                  cmt = 1, Q = c(1, 1, 10))
  a <- as.data.frame(mrgsim(mod, data = d, nocb = TRUE, rtol = 1e-11, atol = 1e-13))
  b <- as.data.frame(mrgsim(ref, data = d, nocb = TRUE, rtol = 1e-11, atol = 1e-13))
  expect_equal(a$CENT, b$CENT, tolerance = 1e-6)
})

test_that("lincmt handles a very large infusion rate", {
  mod <- mcode("k2-bigrate", "$PARAM K10 = 0.1\n$CMT CENT\n$LINCMT", 
               quiet = TRUE)
  out <- mrgsim(mod, ev(amt = 1e7, rate = 1e7), end = 1, delta = 1)
  expect_equal(out$CENT[3], 1e7 * (-expm1(-0.1)) / 0.1, tolerance = 1e-8)
})

test_that("lincmt matches lsoda for random linear models with changing rates", {
  # 4 compartments, every possible rate as a parameter; a rate of 0 removes
  # the flow. Rates change across IDs (some IDs repeat the previous rates, 
  # which exercises reuse of the decomposition) and within an ID.
  n <- 4
  flows <- expand.grid(from = 1:n, to = 0:n)
  flows <- flows[flows$from != flows$to, ]
  nm <- paste0("K", flows$from, flows$to)
  code <- paste(
    paste0("$PARAM ", paste(nm, "= 0", collapse = ", ")),
    "$CMT A B C D", 
    "$LINCMT",
    sep = "\n"
  )
  mod <- mcode("k2-random", code, quiet = TRUE)
  ref <- solver(mod, "lsoda")
  
  set.seed(20261222)
  # Reversible exchange K_ij = Q_ij/V_i with no elimination and volumes 
  # 3.1, 3.8, ...: the derivative is zero at that amount vector for any Q, so 
  # a check at that vector alone can't see a change in Q
  vol <- 3.1 + 0.7 * (seq_len(n) - 1)
  exchange <- function() {
    ans <- setNames(numeric(length(nm)), nm)
    for(i in 1:(n - 1)) {
      for(j in (i + 1):n) {
        q <- runif(1, 0.1, 2)
        ans[paste0("K", i, j)] <- q / vol[i]
        ans[paste0("K", j, i)] <- q / vol[j]
      }
    }
    ans
  }
  rates <- function() {
    if(runif(1) < 0.5) return(exchange())
    ans <- runif(length(nm), 0.02, 1) * (runif(length(nm)) < 0.5)
    setNames(ans, nm)
  }
  for(rep in 1:20) {
    nid <- 6
    r <- rates()
    recs <- lapply(seq_len(nid), function(id) {
      times <- c(0, sort(sample(1:30, 3)), 40)
      # first records of an ID share the same rates; one later record changes
      # them in most IDs
      k <- do.call(rbind, rep(list(r), length(times)))
      if(id %% 3 != 0) r <<- rates()
      if(runif(1) < 0.7) {
        k[3:nrow(k), ] <- rep(rates(), each = nrow(k) - 2)
      }
      d <- data.frame(ID = id, time = times, evid = 0, amt = 0, cmt = 1, rate = 0)
      d$evid[1] <- 1
      d$amt[1] <- 100
      d$cmt[1] <- sample(1:n, 1)
      if(runif(1) < 0.4) d$rate[1] <- 20
      cbind(d, as.data.frame(k))
    })
    d <- do.call(rbind, recs)
    a <- mrgsim_df(mod, d, nocb = TRUE, rtol = 1e-10, atol = 1e-12, delta = 5, end = 40)
    b <- mrgsim_df(ref, d, nocb = TRUE, rtol = 1e-10, atol = 1e-12, delta = 5, end = 40)
    expect_equal(a[, c("A", "B", "C", "D")], b[, c("A", "B", "C", "D")], 
                 tolerance = 1e-6)
  }
})

test_that("lincmt sees a coefficient that is tiny at the scale of the probe", {
  # Amounts in pg with the coefficient of AUC scaled to mg: the coefficient 
  # is 1e-10 once SS_ADVANCE clears, but the amounts are around 1e11
  code <- '
$PARAM K10 = 0.1, V = 10, SCALE = 1e-9
$CMT CENT AUC
$LINCMT
dxdt_AUC = SS_ADVANCE ? 0.0 : CENT/V * SCALE;
'
  mod <- mcode("k2-ss-units", code, quiet = TRUE)
  for(k in c(1, 1e9)) {
    run <- function(solver_name) {
      out <- mrgsim(
        param(solver(mod, solver_name), SCALE = 1/k), 
        ev(amt = 100 * k, ii = 12, ss = 1), 
        end = 12, delta = 4, rtol = 1e-11, atol = 1e-13
      )
      tail(out$AUC, 1)
    }
    expect_equal(run("expm"), 100, tolerance = 1e-6)
    expect_equal(run("expm"), run("lsoda"), tolerance = 1e-6)
  }
  
  # A rate that changes from 0 to a tiny value while the amount is huge
  mod <- mcode("k2-tiny-rate", "$PARAM K12 = 0\n$CMT A B\n$LINCMT", 
               quiet = TRUE)
  d <- data.frame(ID = 1, time = 0:3, evid = c(1, 0, 0, 0), 
                  amt = c(1e10, 0, 0, 0), cmt = 1, K12 = c(0, 0, 1e-10, 1e-10))
  out <- mrgsim(mod, data = d, nocb = TRUE, rtol = 1e-11, atol = 1e-13)
  expect_equal(out$B[4], 2, tolerance = 1e-6)
  ref <- mrgsim(solver(mod, "lsoda"), data = d, nocb = TRUE, rtol = 1e-11, 
                atol = 1e-13)
  expect_equal(out$B, ref$B, tolerance = 1e-6)
})

test_that("as.list exposes the generated equations for lincmt", {
  code <- '
$PARAM KA = 1, K10 = 0.2, K12 = 0.3, K21 = 0.1
$CMT GUT CENT PERIPH
$LINCMT
'
  mod <- mcode("lincmt-as-list", code, compile = FALSE)
  eq <- as.list(mod)[["lincmt"]]
  expect_is(eq, "character")
  expect_length(eq, 3)
  expect_match(eq[1], "^dxdt_GUT = ")
  expect_identical(mod$lincmt, eq)
  mod <- mcode("lincmt-as-list-none", "$PARAM CL = 1\n$CMT A\n$ODE dxdt_A = -CL*A;", 
               compile = FALSE)
  expect_false("lincmt" %in% names(as.list(mod)))
})
