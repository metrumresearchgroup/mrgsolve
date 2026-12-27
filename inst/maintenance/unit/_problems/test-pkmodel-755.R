# Extracted from test-pkmodel.R:755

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
code <- "$PARAM CL = 1, V = 10\n"
expect_error(
    mcode(
      "pk1-extra-cmt",
      paste0(code, "$CMT GUT CENT\n$PKMODEL advan = 1"),
      compile = FALSE
    ),
    "AUC"
  )
expect_error(
    mcode(
      "pk1-extra-init",
      paste0(code, "$INIT GUT = 0, CENT = 0\n$PKMODEL advan = 1"),
      compile = FALSE
    ),
    "AUC"
  )
expect_error(
    mcode(
      "pk1-named-auc",
      paste0(code, "$CMT CENT AUC\n$PKMODEL advan = 1"),
      compile = FALSE
    ),
    "requires 1 compartments"
  )
expect_s4_class(
    mcode(
      "pk1-custom-auc",
      paste0(code, "$CMT CENT EXPOSURE\n$PKMODEL advan = 1, auc = TRUE"),
      compile = FALSE
    ),
    "mrgmod"
  )
