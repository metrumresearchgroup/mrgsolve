# Extracted from test-pkmodel.R:681

# prequel ----------------------------------------------------------------------
library(testthat)
library(mrgsolve)
library(dplyr)
Sys.setenv(R_TESTS="")
options("mrgsolve_mread_quiet"=TRUE)
project <- file.path(system.file(package="mrgsolve"), "models")
context("Compare PKMODEL with equivalent ODEs")
ode <- mrgsolve:::house(rtol = 1E-9, atol = 1E-9) %>% param(CL=1,VC=20,KA=1.1)
code1 <- '
$PARAM CL=1, V=20, KA=1.1
$PKMODEL cmt = "GUT CENT", depot = TRUE
'
pred1 <- mcode("test13.2", code1)
ode <- mcode("pkmodel_1", {'
$PARAM CL = 1, V = 20, KA = 1.1
$CMT GUT CENT
$ODE
dxdt_GUT = -KA*GUT;
dxdt_CENT = KA*GUT-(CL/V)*CENT;
'}, rtol = 1E-9, atol = 1E-9)
project <- file.path(system.file(package="mrgsolve"), "models")
ode_code <- '
$PARAM CL=1, VC=20, Q=4, KA=1.1, VP=300
$CMT GUT CENT PER
$ODE
dxdt_GUT = -KA*GUT;
dxdt_CENT = KA*GUT - CENT*(CL+Q)/VC + PER*Q/VP;
dxdt_PER = CENT*Q/VC - PER*Q/VP;
'
pred2 <- '
$PARAM CL=1, V2=20, KA=1.1, Q=4, V3=300
$PKMODEL cmt = "GUT CENT PER", depot = TRUE
'
ode <- mcode("test13_3",ode_code, rtol = 1E-9, atol = 1E-9)
pred2 <- mcode("test13_5",pred2, rtol = 1E-9, atol = 1E-9)
ode3_code <- '
$PARAM CL=1, V2=20, Q3=4, KA=1.1, V3=300, Q4=0.8, V4=50
$CMT GUT CENT PER1 PER2
$ODE
double k10 = CL/V2;
double k12 = Q3/V2;
double k21 = Q3/V3;
double k13 = Q4/V2;
double k31 = Q4/V4;

dxdt_GUT  = -KA*GUT;
dxdt_CENT = KA*GUT - (k10+k12+k13)*CENT + k21*PER1 + k31*PER2;
dxdt_PER1 = k12*CENT - k21*PER1;
dxdt_PER2 = k13*CENT - k31*PER2;
'
pred3_code <- '
$PARAM CL=1, V2=20, KA=1.1, Q3=4, V3=300, Q4=0.8, V4=50
$PKMODEL cmt = "GUT CENT PER1 PER2", depot = TRUE
'
ode3 <- mcode("ode3cmt", ode3_code, rtol = 1E-9, atol = 1E-9)
pred3 <- mcode("pk3cmt", pred3_code, rtol = 1E-9, atol = 1E-9)
ode3nd_code <- '
$PARAM CL=1, V1=20, Q2=4, V2=300, Q3=0.8, V3=50
$CMT CENT PER1 PER2
$ODE
double k10 = CL/V1;
double k12 = Q2/V1;
double k21 = Q2/V2;
double k13 = Q3/V1;
double k31 = Q3/V3;

dxdt_CENT = -(k10+k12+k13)*CENT + k21*PER1 + k31*PER2;
dxdt_PER1 = k12*CENT - k21*PER1;
dxdt_PER2 = k13*CENT - k31*PER2;
'
pred3nd_code <- '
$PARAM CL=1, V1=20, Q2=4, V2=300, Q3=0.8, V3=50
$PKMODEL cmt = "CENT PER1 PER2", depot = FALSE
'
ode3nd <- mcode("ode3cmt_nd", ode3nd_code, rtol = 1E-9, atol = 1E-9)
pred3nd <- mcode("pk3cmt_nd", pred3nd_code, rtol = 1E-9, atol = 1E-9)
context("PKMODEL advan argument")

# test -------------------------------------------------------------------------
par <- "$PARAM CL = 1.3, V2 = 20, Q = 2, V3 = 10, KA = 0.9\n"
mod <- mcode(
    "pk2-auc-sim",
    paste0(par, "$PKMODEL advan = 4, auc = TRUE"),
    quiet = TRUE
  )
ode <- mcode(
    "pk2-auc-ode",
    paste0(
      par, "$CMT A1 A2 A3 AUC\n$ODE\n",
      "dxdt_A1 = -KA*A1;\n",
      "dxdt_A2 = KA*A1 - (CL+Q)/V2*A2 + Q/V3*A3;\n",
      "dxdt_A3 = Q/V2*A2 - Q/V3*A3;\n",
      "dxdt_AUC = A2/V2;"
    ),
    quiet = TRUE,
    rtol = 1e-12,
    atol = 1e-14
  )
dose <- c(
    ev(amt = 100),
    ev(amt = 50, cmt = 2, time = 5, rate = 10),
    ev(amt = 100, time = 24)
  )
a <- mrgsim_df(mod, dose, end = 72, delta = 0.5)
b <- mrgsim_df(ode, dose, end = 72, delta = 0.5)
expect_equal(a$AUC, b$AUC, tolerance = 1e-9)
expect_equal(a$A2, b$A2, tolerance = 1e-6)
ss <- ev(amt = 100, ii = 12, ss = 1)
out <- mrgsim_df(mod, ss, end = 12, delta = 12)
expect_equal(out$AUC[out$time == 0][1], 0)
expect_equal(out$AUC[out$time == 12], 100/1.3, tolerance = 1e-6)
