# Copyright (C) 2013 - 2026  Metrum Research Group
#
# This file is part of mrgsolve.
#
# mrgsolve is free software: you can redistribute it and/or modify it
# under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 2 of the License, or
# (at your option) any later version.
#
# mrgsolve is distributed in the hope that it will be useful, but
# WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with mrgsolve.  If not, see <http://www.gnu.org/licenses/>.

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

test_that("ADVAN2 same as ODE - initial condition", {
  out1 <- ode  %>% init(CENT=1000) %>%
    Req(GUT,CENT) %>% mrgsim(end=24,delta=0.1 ,digits=5, rtol = 1E-12)
  
  out2 <- pred1 %>% init(CENT=1000) %>% 
    Req(GUT,CENT) %>% mrgsim(end = 24, delta=0.1, digits=5)
  
  expect_equal(out1$CENT,out2$CENT)
  expect_equal(names(out1),names(out2))
})


test_that("ADVAN2 same as ODE - GUT,bolus,addl", {
  e <- ev(amt=100,ii=48,addl=4)
  out1 <- ode  %>% ev(e) %>%
    Req(GUT,CENT) %>% mrgsim(end=264,delta=0.1,rtol = 1E-12)
  out2 <- pred1 %>% ev(e) %>%
    Req(GUT,CENT) %>% mrgsim(end=264,delta=0.1)
  
  expect_equal(out1$CENT,out2$CENT)
})


test_that("ADVAN2 same as ODE - GUT,infus,addl", {
  e <- ev(amt=1000,rate=50,ii=48,addl=4,cmt=1)
  out1 <- ode  %>% ev(e) %>%
    Req(CENT) %>% mrgsim(end=264,delta=0.1 ,digits=5,hmax=0.1,atol=1E-12,rtol=1E-12)
  out2 <- pred1 %>% ev(e) %>%
    Req(CENT) %>% mrgsim(end=264,delta=0.1,digits=5)
  
  expect_equal(out1$CENT,out2$CENT)
})

test_that("ADVAN2 same as ODE - CENT,infus,addl", {
  e <- ev(amt=1000,rate=50,ii=48,addl=4,cmt=1)
  out1 <- ode  %>% ev(e) %>% 
    Req(CENT) %>% mrgsim(end=264,delta=0.1 ,digits=5,hmax=0.1,atol=1E-12,rtol=1E-12)
  out2 <- pred1 %>% ev(e) %>%
    Req(CENT) %>% mrgsim(end=264,delta=0.1,digits=5)
  e2 <- ev(amt=1000,rate=50,ii=48,addl=4,cmt=1)
  out3 <- pred1 %>% ev(e2) %>% 
    Req(CENT) %>% mrgsim(end=264,delta=0.1,digits=5)
  
  expect_equal(out1$CENT,out2$CENT)
  expect_equal(out1$CENT,out3$CENT)
})


test_that("ADVAN2 same as ODE - CENT,infus,ss,addl", {
  e <- ev(amt=1000,rate=50,ii=48,addl=4,cmt=1,ss=1)
  out1 <- ode  %>% ev(e) %>%
    mrgsim(end=264,delta=0.1 ,digits=5,hmax=0.1,atol=1E-12,rtol=1E-12, 
           recsort=3)
  out2 <- pred1 %>% ev(e) %>%
    mrgsim(end=264,delta=0.1,digits=5,recsort=3)
  expect_equal(out1$CENT,out2$CENT)
})

test_that("ADVAN2 same as ODE - GUT,bolus,ss,addl", {
  e <- ev(amt=1000,ii=12,addl=16,cmt=1,ss=1)
  out1 <- ode  %>% ev(e) %>%
    Req(CENT) %>% mrgsim(end=264,delta=0.1 ,digits=5,
                         hmax=0.1,atol=1E-12,rtol=1E-12)
  out2 <- pred1 %>% ev(e) %>%
    Req(CENT) %>% mrgsim(end=264,delta=0.1,digits=5)
  
  expect_equal(out1$CENT,out2$CENT)
})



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

test_that("ADVAN4 same as ODE - initial condition", {
  out1 <- ode  %>% init(GUT=1000) %>%
    Req(GUT,CENT) %>% mrgsim(end=24,delta=0.1 ,digits=5)
  out2 <- pred2 %>% init(GUT=1000) %>%
    Req(GUT,CENT) %>% mrgsim(end=24,delta=0.1,digits=5)
  
  
  expect_equal(out1$CENT,out2$CENT)
  expect_equal(names(out1),names(out2))
})

test_that("ADVAN4 same as ODE - GUT,bolus,addl", {
  e <- ev(amt=100,ii=48,addl=4)
  out1 <- ode  %>% ev(e) %>%
    Req(GUT,CENT,PER) %>% mrgsim(end=264,delta=0.1 ,digits=5)
  out2 <- pred2 %>% ev(e) %>%
    Req(GUT,CENT,PER) %>% mrgsim(end=264,delta=0.1,digits=5)
  
  expect_equal(out1$CENT,out2$CENT)
  expect_equal(out1$PER,out2$PER)
})

test_that("ADVAN4 same as ODE - GUT,infus,addl", {
  e <- ev(amt=1000,rate=50,ii=48,addl=4)
  out1 <- ode  %>% ev(e) %>%
    Req(CENT,PER) %>% mrgsim(end=264,delta=0.1 ,digits=5,hmax=0.1,atol=1E-12,rtol=1E-12)
  out2 <- pred2 %>% ev(e) %>%
    Req(CENT,PER) %>% mrgsim(end=264,delta=0.1,digits=5)
  
  expect_equal(out1$CENT,out2$CENT)
  expect_equal(out1$PER,out2$PER)
})

test_that("ADVAN4 same as ODE - CENT,infus,addl", {
  
  e <- ev(amt=1000,rate=50,ii=48,addl=4,cmt=1)
  out1 <- ode  %>% ev(e) %>% 
    Req(CENT,PER) %>% mrgsim(end=264,delta=0.1 ,digits=5,hmax=0.1,atol=1E-12,rtol=1E-12)
  
  e <- ev(amt=1000,rate=50,ii=48,addl=4,cmt=1)
  out3 <- pred2 %>% ev(e) %>% 
    Req(CENT,PER) %>% mrgsim(end=264,delta=0.1,digits=5)
  
  expect_equal(out1$CENT,out3$CENT)
  expect_equal(out1$PER,out3$PER)
})


test_that("ADVAN4 same as ODE - CENT,infus,ss,addl", {
  e <- ev(amt=1000,rate=50,ii=48,addl=4,cmt=2,ss=1)
  out1 <- ode  %>% ev(e) %>%
    Req(CENT,PER) %>% mrgsim(end=264,delta=0.1 ,digits=5,hmax=0.1,atol=1E-12,rtol=1E-12)
  out2 <- pred2 %>% ev(e) %>%
    Req(CENT,PER) %>% mrgsim(end=264,delta=0.1,digits=5)
  
  expect_equal(out1$CENT,out2$CENT)
  expect_equal(out1$PER,out2$PER)
})

test_that("ADVAN4 same as ODE - GUT,bolus,ss,addl", {
  ode <- update(ode, rtol = 1e-8, atol = 1e-15)
  pred2 <- update(pred2, rtol = 1e-8, atol = 1e-15)
  e <- ev(amt=100,ii=12,addl=16,cmt=1,ss=1)
  out1<- ode  %>% ev(e) %>%
    mrgsim(end=264,delta=0.1 ,digits=5,hmax=0.1)
  out2 <- pred2 %>% ev(e) %>%
    mrgsim(end=264,delta=0.1,digits=5)
  expect_equal(out1$CENT,out2$CENT)
  expect_equal(out1$PER,out2$PER)
})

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

test_that("ADVAN12 same as ODE - initial condition", {
  out1 <- ode3  %>% init(CENT=1000) %>%
    Req(GUT,CENT,PER1,PER2) %>% mrgsim(end=24,delta=0.1,digits=5)
  out2 <- pred3 %>% init(CENT=1000) %>%
    Req(GUT,CENT,PER1,PER2) %>% mrgsim(end=24,delta=0.1,digits=5)
  
  expect_equal(out1$CENT,out2$CENT)
  expect_equal(out1$PER1,out2$PER1)
  expect_equal(out1$PER2,out2$PER2)
  expect_equal(names(out1),names(out2))
})

test_that("ADVAN12 same as ODE - GUT,bolus,addl", {
  e <- ev(amt=100,ii=48,addl=4)
  out1 <- ode3  %>% ev(e) %>%
    Req(GUT,CENT,PER1,PER2) %>% mrgsim(end=264,delta=0.1,digits=5)
  out2 <- pred3 %>% ev(e) %>%
    Req(GUT,CENT,PER1,PER2) %>% mrgsim(end=264,delta=0.1,digits=5)
  
  expect_equal(out1$CENT,out2$CENT)
  expect_equal(out1$PER1,out2$PER1)
  expect_equal(out1$PER2,out2$PER2)
})

test_that("ADVAN12 same as ODE - GUT,infus,addl", {
  e <- ev(amt=1000,rate=50,ii=48,addl=4)
  out1 <- ode3  %>% ev(e) %>%
    Req(CENT,PER1,PER2) %>% mrgsim(end=264,delta=0.1,digits=5,hmax=0.1,atol=1E-12,rtol=1E-12)
  out2 <- pred3 %>% ev(e) %>%
    Req(CENT,PER1,PER2) %>% mrgsim(end=264,delta=0.1,digits=5)
  
  expect_equal(out1$CENT,out2$CENT)
  expect_equal(out1$PER1,out2$PER1)
  expect_equal(out1$PER2,out2$PER2)
})

test_that("ADVAN12 same as ODE - CENT,infus,addl", {
  e <- ev(amt=1000,rate=50,ii=48,addl=4,cmt=1)
  out1 <- ode3  %>% ev(e) %>%
    Req(CENT,PER1,PER2) %>% mrgsim(end=264,delta=0.1,digits=5,hmax=0.1,atol=1E-12,rtol=1E-12)
  
  e2 <- ev(amt=1000,rate=50,ii=48,addl=4,cmt=1)
  out2 <- pred3 %>% ev(e2) %>%
    Req(CENT,PER1,PER2) %>% mrgsim(end=264,delta=0.1,digits=5)
  
  expect_equal(out1$CENT,out2$CENT)
  expect_equal(out1$PER1,out2$PER1)
  expect_equal(out1$PER2,out2$PER2)
})

test_that("ADVAN12 same as ODE - CENT,infus,ss,addl", {
  e <- ev(amt=1000,rate=50,ii=48,addl=4,cmt=2,ss=1)
  out1 <- ode3  %>% ev(e) %>%
    Req(CENT,PER1,PER2) %>% mrgsim(end=264,delta=0.1,digits=5,hmax=0.1,atol=1E-12,rtol=1E-12)
  out2 <- pred3 %>% ev(e) %>%
    Req(CENT,PER1,PER2) %>% mrgsim(end=264,delta=0.1,digits=5)
  
  expect_equal(out1$CENT,out2$CENT)
  expect_equal(out1$PER1,out2$PER1)
  expect_equal(out1$PER2,out2$PER2)
})

test_that("ADVAN12 same as ODE - GUT,bolus,ss,addl", {
  ode3a <- update(ode3, rtol = 1e-8, atol = 1e-15, ss_rtol = 1e-4)
  pred3a <- update(pred3, rtol = 1e-8, atol = 1e-15, ss_rtol = 1e-4)
  e <- ev(amt=100,ii=12,addl=16,cmt=1,ss=1)
  out1 <- ode3a  %>% ev(e) %>%
    mrgsim(end=264,delta=0.1,digits=5,hmax=0.1)
  out2 <- pred3a %>% ev(e) %>%
    mrgsim(end=264,delta=0.1,digits=5)
  
  expect_equal(out1$CENT,out2$CENT)
  expect_equal(out1$PER1,out2$PER1)
  expect_equal(out1$PER2,out2$PER2)
})

## ADVAN11 (no depot, 3 compartments)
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

test_that("ADVAN11 same as ODE - initial condition", {
  out1 <- ode3nd  %>% init(CENT=1000) %>%
    Req(CENT,PER1,PER2) %>% mrgsim(end=24,delta=0.1,digits=5)
  out2 <- pred3nd %>% init(CENT=1000) %>%
    Req(CENT,PER1,PER2) %>% mrgsim(end=24,delta=0.1,digits=5)
  
  expect_equal(out1$CENT,out2$CENT)
  expect_equal(out1$PER1,out2$PER1)
  expect_equal(out1$PER2,out2$PER2)
})

test_that("ADVAN11 same as ODE - CENT,bolus,addl", {
  e <- ev(amt=100,ii=48,addl=4,cmt=1)
  out1 <- ode3nd  %>% ev(e) %>%
    Req(CENT,PER1,PER2) %>% mrgsim(end=264,delta=0.1,digits=5)
  out2 <- pred3nd %>% ev(e) %>%
    Req(CENT,PER1,PER2) %>% mrgsim(end=264,delta=0.1,digits=5)
  
  expect_equal(out1$CENT,out2$CENT)
  expect_equal(out1$PER1,out2$PER1)
  expect_equal(out1$PER2,out2$PER2)
})

test_that("ADVAN11 same as ODE - CENT,infus,addl", {
  e <- ev(amt=1000,rate=50,ii=48,addl=4,cmt=1)
  out1 <- ode3nd  %>% ev(e) %>%
    Req(CENT,PER1,PER2) %>% mrgsim(end=264,delta=0.1,digits=5,hmax=0.1,atol=1E-12,rtol=1E-12)
  out2 <- pred3nd %>% ev(e) %>%
    Req(CENT,PER1,PER2) %>% mrgsim(end=264,delta=0.1,digits=5)
  
  expect_equal(out1$CENT,out2$CENT)
  expect_equal(out1$PER1,out2$PER1)
  expect_equal(out1$PER2,out2$PER2)
})

test_that("ADVAN11 same as ODE - CENT,infus,ss,addl", {
  e <- ev(amt=1000,rate=50,ii=48,addl=4,cmt=1,ss=1)
  out1 <- ode3nd  %>% ev(e) %>%
    Req(CENT,PER1,PER2) %>% mrgsim(end=264,delta=0.1,digits=5,hmax=0.1,atol=1E-12,rtol=1E-12)
  out2 <- pred3nd %>% ev(e) %>%
    Req(CENT,PER1,PER2) %>% mrgsim(end=264,delta=0.1,digits=5)
  
  expect_equal(out1$CENT,out2$CENT)
  expect_equal(out1$PER1,out2$PER1)
  expect_equal(out1$PER2,out2$PER2)
})

test_that("Incorrect number of compartments causes error", {
  code <- '$PKMODEL cmt="GUT CENT OTHER PERIPH", depot = TRUE'
  expect_error(mod <- mcode("a2error3",code))
})

test_that("Error when KA==K10 in 1 compartment model", {
  mod <- param(pred1, KA = 1.5, CL = 1.5, V = 1)
  expect_error(mrgsim(mod), "k10 is too close to ka")
  mod <- param(mod, V = 1 + 5e-14)
  expect_is(mrgsim(mod), "mrgsims")
  mod <- param(mod, V = 1 + 1e-14)
  expect_error(mrgsim(mod), "k10 is too close to ka")
})

context("PKMODEL advan argument")

test_that("advan=1 sets up 1-cmt no depot with default compartments", {
  code <- '
$PARAM CL=1, V=20
$PKMODEL advan = 1
'
  mod <- mcode("advan1_test", code, compile = FALSE)
  expect_equal(mod@advan, 1L)
  expect_equal(mod@trans, 2L)
  expect_equal(names(init(mod)), "A1")
})

test_that("advan=2 sets up 1-cmt with depot and default compartments", {
  code <- '
$PARAM CL=1, V=20, KA=1
$PKMODEL advan = 2
'
  mod <- mcode("advan2_test", code, compile = FALSE)
  expect_equal(mod@advan, 2L)
  expect_equal(mod@trans, 2L)
  expect_equal(names(init(mod)), c("A1", "A2"))
})

test_that("advan=4 sets up 2-cmt with depot and default compartments", {
  code <- '
$PARAM CL=1, V2=20, Q=2, V3=10, KA=1
$PKMODEL advan = 4
'
  mod <- mcode("advan4_test", code, compile = FALSE)
  expect_equal(mod@advan, 4L)
  expect_equal(mod@trans, 4L)
  expect_equal(names(init(mod)), c("A1", "A2", "A3"))
})

test_that("advan=11 sets up 3-cmt no depot with default compartments", {
  code <- '
$PARAM CL=1, V1=20, Q2=2, V2=10, Q3=0.5, V3=50
$PKMODEL advan = 11
'
  mod <- mcode("advan11_test", code, compile = FALSE)
  expect_equal(mod@advan, 11L)
  expect_equal(mod@trans, 4L)
  expect_equal(names(init(mod)), c("A1", "A2", "A3"))
})

test_that("advan=12 sets up 3-cmt with depot and default compartments", {
  code <- '
$PARAM CL=1, V2=20, Q3=2, V3=10, Q4=0.5, V4=50, KA=1
$PKMODEL advan = 12
'
  mod <- mcode("advan12_test", code, compile = FALSE)
  expect_equal(mod@advan, 12L)
  expect_equal(mod@trans, 4L)
  expect_equal(names(init(mod)), c("A1", "A2", "A3", "A4"))
})

test_that("advan argument with custom cmt names", {
  code <- '
$PARAM CL=1, V2=20, Q3=2, V3=10, Q4=0.5, V4=50, KA=1
$PKMODEL advan = 12, cmt = "GUT CENT PER1 PER2"
'
  mod <- mcode("advan12_cmt_test", code, compile = FALSE)
  expect_equal(mod@advan, 12L)
  expect_equal(mod@trans, 4L)
  expect_equal(names(init(mod)), c("GUT", "CENT", "PER1", "PER2"))
})

test_that("invalid advan value causes error", {
  code <- '
$PARAM CL=1, V=20
$PKMODEL advan = 5
'
  expect_error(
    mcode("advan5_test", code, compile = FALSE),
    "advan must be 1, 2, 3, 4, 11, or 12"
  )
})

test_that("advan=12 produces same results as ncmt=3 depot=TRUE", {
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
  
  advan_code <- '
$PARAM CL=1, V2=20, KA=1.1, Q3=4, V3=300, Q4=0.8, V4=50
$PKMODEL advan = 12, cmt = "GUT CENT PER1 PER2"
'
  
  ode3 <- mcode("advan12_ode_ref", ode3_code, rtol = 1E-9, atol = 1E-9)
  pk3 <- mcode("advan12_run_test", advan_code, rtol = 1E-9, atol = 1E-9)
  
  e <- ev(amt = 100, ii = 48, addl = 4)
  out1 <- ode3 %>% ev(e) %>%
    Req(GUT,CENT,PER1,PER2) %>% mrgsim(end = 264, delta = 0.1, digits = 5)
  out2 <- pk3 %>% ev(e) %>%
    Req(GUT,CENT,PER1,PER2) %>% mrgsim(end = 264, delta = 0.1, digits = 5)
  
  expect_equal(out1$CENT, out2$CENT)
  expect_equal(out1$PER1, out2$PER1)
  expect_equal(out1$PER2, out2$PER2)
})

test_that("advan=11 produces same results as ncmt=3 depot=FALSE", {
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
  
  advan_code <- '
$PARAM CL=1, V1=20, Q2=4, V2=300, Q3=0.8, V3=50
$PKMODEL advan = 11, cmt = "CENT PER1 PER2"
'
  
  ode3nd <- mcode("advan11_ode_ref", ode3nd_code, rtol = 1E-9, atol = 1E-9)
  pk3nd <- mcode("advan11_run_test", advan_code, rtol = 1E-9, atol = 1E-9)
  
  e <- ev(amt = 100, ii = 48, addl = 4, cmt = 1)
  out1 <- ode3nd %>% ev(e) %>%
    Req(CENT,PER1,PER2) %>% mrgsim(end = 264, delta = 0.1, digits = 5)
  out2 <- pk3nd %>% ev(e) %>%
    Req(CENT,PER1,PER2) %>% mrgsim(end = 264, delta = 0.1, digits = 5)
  
  expect_equal(out1$CENT, out2$CENT)
  expect_equal(out1$PER1, out2$PER1)
  expect_equal(out1$PER2, out2$PER2)
})

test_that("advan 11 and 12 won't compile without the right parameters", {
  code <- "$PKMODEL advan = 11\n$PARAM CL=1,V2=2,Q=2,V3=2,Q3=2"
  expect_error(
    mcode("test_advan_11_parameters", code), 
    "Required PK parameters not found: V1,Q2"
  )
  
  code <- "$PKMODEL advan = 12\n$PARAM CL=1,V2=2,Q=2,V3=2,Q3=2"
  expect_error(
    mcode("test_advan_12_parameters", code),
    "Required PK parameters not found: KA,Q4,V4"
  )
})

test_that("compartments are added when advan supplied", {
  code1 <- "$PARAM CL = 1, V = 2, KA = 3"
  code2 <- "$PKMODEL advan = 2"
  mod <- mcode("advan-test-1", c(code1, code2), compile = FALSE)
  expect_is(mod, "mrgmod")
  expect_length(init(mod), 2)
  expect_equal(names(init(mod)), c("A1", "A2"))
  
  code1 <- "$PARAM CL = 1, V2 = 20, Q3 = 2, V3 = 10, Q4 = 0.5, V4 = 50, KA = 1"
  code2 <- "$PKMODEL advan = 12"
  mod <- mcode("advan-test-2", c(code1, code2), compile = FALSE)
  expect_is(mod, "mrgmod")
  expect_length(init(mod), 4)
  expect_equal(names(init(mod)), c("A1", "A2", "A3", "A4"))
})

test_that("compartments are not added when supplied elsewhere", {
  code1 <- "$PARAM CL = 1, V1 = 2, Q = 3, V2 = 3"
  code2 <- "$PKMODEL advan = 3"
  code3 <- "$CMT B1 B2"
  mod <- mcode("advan-test-3", c(code1, code2, code3), compile = FALSE)
  expect_is(mod, "mrgmod")
  expect_length(init(mod), 2)
  expect_equal(names(init(mod)), c("B1", "B2"))
  
  code1 <- "$PARAM CL = 1, V1 = 20, Q2 = 2, V2 = 10, Q3 = 0.5, V3 = 5"
  code2 <- "$PKMODEL advan = 11"
  code3 <- "$INIT C1 = 1, C2 = 2, C3 = 3"
  expect_is(mod, "mrgmod")
  mod <- mcode("advan-test-4", c(code1, code2, code3), compile = FALSE)
  expect_length(init(mod), 3)
  expect_equal(names(init(mod)), c("C1", "C2", "C3"))
  
  code1 <- "
  $YAML
  param: {CL: 1, V: 2, KA: 3}
  cmt: [xx,zz]
  pkmodel: {advan: 2}
  "
  code2 <- NULL#"$PKMODEL advan = 2"
  mod <- mcode("advan-test-5", c(code1, code2), compile = FALSE)
  expect_is(mod, "mrgmod")
  expect_length(init(mod), 2)
  expect_equal(names(init(mod)), c("xx", "zz"))
})

test_that("auc = TRUE adds an AUC compartment to closed-form models", {
  code <- "$PARAM CL = 1.3, V2 = 20, Q = 2, V3 = 10, KA = 0.9\n"
  mod <- mcode(
    "pk2-auc",
    paste0(code, "$PKMODEL advan = 4, auc = TRUE"),
    compile = FALSE
  )
  expect_equal(names(init(mod)), c("A1", "A2", "A3", "AUC"))
  mod <- mcode(
    "pk2-auc-cmt",
    paste0(
      code,
      "$PKMODEL ncmt = 2, depot = TRUE, cmt = 'GUT CENT PERIPH AUC', auc = TRUE"
    ),
    compile = FALSE
  )
  expect_equal(names(init(mod)), c("GUT", "CENT", "PERIPH", "AUC"))
  expect_error(
    mcode(
      "pk2-auc-bad",
      paste0(code, "$CMT GUT CENT PERIPH\n$PKMODEL advan = 4, auc = TRUE"),
      compile = FALSE
    ),
    "AUC"
  )
})

test_that("explicit ncmt is not overwritten by cmt when auc = TRUE", {
  code <- "$PARAM CL = 1.3, V2 = 20, Q = 2, V3 = 10\n"
  expect_error(
    mcode(
      "pk2-auc-noauccmt",
      paste0(code, "$PKMODEL ncmt = 2, cmt = 'CENT PERIPH', auc = TRUE"),
      compile = FALSE
    ),
    "requires 3 compartments"
  )
  # ncmt is inferred from cmt when it is not supplied
  mod <- mcode(
    "pk1-auc-infer",
    paste0("$PARAM CL = 1, V = 10\n$PKMODEL cmt = 'CENT AUC', auc = TRUE"),
    compile = FALSE
  )
  expect_equal(names(init(mod)), c("CENT", "AUC"))
  expect_equal(mod@advan, 1)
})

test_that("closed-form AUC matches ODE, infusion and steady state", {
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
  # AUC over one steady-state interval is dose / CL
  ss <- ev(amt = 100, ii = 12, ss = 1)
  out <- mrgsim_df(mod, ss, end = 12, delta = 12)
  expect_equal(out$AUC[out$time == 0][1], 0)
  expect_equal(out$AUC[out$time == 12], 100/1.3, tolerance = 1e-6)
  # AUC compartment does not change the other compartments
  plain <- mcode("pk2-plain", paste0(par, "$PKMODEL advan = 4"), quiet = TRUE)
  p <- mrgsim_df(plain, dose, end = 72, delta = 0.5)
  expect_equal(
    a[, c("A1", "A2", "A3")],
    p[, c("A1", "A2", "A3")],
    tolerance = 1e-12
  )
})

test_that("steady-state AUC matches an ODE accumulator guarded by SS_ADVANCE", {
  cf <- mcode(
    "pk1-auc-cf",
    "$PARAM CL = 1, V = 10\n$PKMODEL advan = 1, auc = TRUE",
    quiet = TRUE
  )
  ode <- mcode(
    "pk1-auc-ode",
    paste0(
      "$PARAM CL = 1, V = 10\n$CMT A1 AUC\n$ODE\n",
      "dxdt_A1 = -(CL/V)*A1;\ndxdt_AUC = SS_ADVANCE ? 0 : A1/V;"
    ),
    quiet = TRUE,
    rtol = 1e-12,
    atol = 1e-14
  )
  for(ss in 1:2) {
    for(rate in c(0, 20)) {
      dose <- c(
        ev(amt = 100, cmt = 1),
        ev(amt = 100, time = 12, ii = 12, ss = ss, rate = rate, cmt = 1)
      )
      a <- mrgsim_df(cf, dose, end = 36, delta = 1, recsort = 3)
      b <- mrgsim_df(ode, dose, end = 36, delta = 1, recsort = 3)
      expect_equal(a$AUC, b$AUC, tolerance = 1e-6)
    }
  }
})

test_that("trailing compartment is AUC only when auc = TRUE", {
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
  # a compartment named AUC is not detected by name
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
})

test_that("AUC compartment honors on/off state", {
  mod <- mcode(
    "pk1-auc-off",
    "$PARAM CL = 1, V = 10\n$PKMODEL advan = 1, auc = TRUE",
    quiet = TRUE
  )
  dose <- c(
    ev(amt = 100, cmt = 1),
    ev(amt = 0, evid = 2, cmt = -2, time = 5),
    ev(amt = 0, evid = 2, cmt = 2, time = 10)
  )
  out <- mrgsim_df(mod, dose, end = 15, delta = 2.5, recsort = 3)
  off <- out[out$time > 5 & out$time <= 10, ]
  expect_true(all(off$AUC == 0))
  cent <- 100 * exp(-0.1 * out$time)
  expect_equal(out$A1, cent, tolerance = 1e-8)
  on <- out[out$time == 15, ]
  expect_equal(
    on$AUC[1],
    100 * (exp(-0.1 * 10) - exp(-0.1 * 15)),
    tolerance = 1e-8
  )
})

test_that("AUC with three-compartment models dosed in the last PK compartment", {
  par <- "$PARAM CL=1, V1=20, Q2=4, V2=300, Q3=0.8, V3=50\n"
  eqs <- paste0(
    "double k10 = CL/V1; double k12 = Q2/V1; double k21 = Q2/V2;\n",
    "double k13 = Q3/V1; double k31 = Q3/V3;\n"
  )
  ode_nd <- mcode(
    "ode3-auc-nd",
    paste0(par, "$CMT CENT PER1 PER2 AUC\n$ODE\n", eqs,
      "dxdt_CENT = -(k10+k12+k13)*CENT + k21*PER1 + k31*PER2;\n",
      "dxdt_PER1 = k12*CENT - k21*PER1;\n",
      "dxdt_PER2 = k13*CENT - k31*PER2;\n",
      "dxdt_AUC = CENT/V1;\n"),
    rtol = 1e-10, atol = 1e-12, quiet = TRUE
  )
  pk_nd <- mcode(
    "pk3-auc-nd",
    paste0(par, "$PKMODEL cmt = 'CENT PER1 PER2 AUC', depot = FALSE, auc = TRUE"),
    rtol = 1e-10, atol = 1e-12, quiet = TRUE
  )
  ode_d <- mcode(
    "ode3-auc-d",
    paste0(par, "$PARAM KA = 1\n$CMT GUT CENT PER1 PER2 AUC\n$ODE\n", eqs,
      "dxdt_GUT = -KA*GUT;\n",
      "dxdt_CENT = KA*GUT - (k10+k12+k13)*CENT + k21*PER1 + k31*PER2;\n",
      "dxdt_PER1 = k12*CENT - k21*PER1;\n",
      "dxdt_PER2 = k13*CENT - k31*PER2;\n",
      "dxdt_AUC = CENT/V1;\n"),
    rtol = 1e-10, atol = 1e-12, quiet = TRUE
  )
  pkpar <- "$PARAM CL=1, V2=20, Q3=4, V3=300, Q4=0.8, V4=50\n"
  pk_d <- mcode(
    "pk3-auc-d",
    paste0(pkpar, "$PARAM KA = 1\n$PKMODEL cmt = 'GUT CENT PER1 PER2 AUC', depot = TRUE, auc = TRUE"),
    rtol = 1e-10, atol = 1e-12, quiet = TRUE
  )
  
  # dose the last physical compartment: PER2 is cmt 3 (no depot) or 4 (depot)
  for(cmt in c(3, 1)) {
    e <- ev(amt = 100, cmt = cmt)
    a <- mrgsim_df(ode_nd, e, end = 48, delta = 4)
    b <- mrgsim_df(pk_nd,  e, end = 48, delta = 4)
    expect_equal(b$PER2, a$PER2, tolerance = 1e-6)
    expect_equal(b$CENT, a$CENT, tolerance = 1e-6)
    expect_equal(b$AUC,  a$AUC,  tolerance = 1e-6)
  }
  for(cmt in c(4, 1)) {
    e <- ev(amt = 100, cmt = cmt)
    a <- mrgsim_df(ode_d, e, end = 48, delta = 4)
    b <- mrgsim_df(pk_d,  e, end = 48, delta = 4)
    expect_equal(b$PER2, a$PER2, tolerance = 1e-6)
    expect_equal(b$CENT, a$CENT, tolerance = 1e-6)
    expect_equal(b$AUC,  a$AUC,  tolerance = 1e-6)
  }
})

test_that("AUC is held during steady state and physical output is unchanged", {
  code <- "$PARAM CL=1, V=10, KA=1\n"
  pk   <- mcode("pk1-ss-auc", paste0(code, "$PKMODEL advan = 2, auc = TRUE"), quiet = TRUE)
  pk0  <- mcode("pk1-ss-noauc", paste0(code, "$PKMODEL advan = 2"), quiet = TRUE)
  e <- ev(amt = 100, ii = 12, addl = 3, ss = 1)
  a <- mrgsim_df(pk,  e, end = 60, delta = 3)
  b <- mrgsim_df(pk0, e, end = 60, delta = 3)
  expect_equal(a$A1, b$A1)
  expect_equal(a$A2, b$A2)
  expect_equal(a$AUC[1], 0)
  expect_true(all(diff(a$AUC) >= 0))
  # each interval at steady state accumulates dose/CL
  expect_equal(a$AUC[a$time == 12], 100, tolerance = 1e-8)
})

test_that("infusion into the AUC compartment is an error", {
  mod <- mcode(
    "pk1-auc-inf",
    "$PARAM CL = 1, V = 10\n$PKMODEL advan = 1, auc = TRUE",
    quiet = TRUE
  )
  expect_error(
    mrgsim_df(mod, ev(amt = 10, rate = 5, cmt = 2), end = 2),
    "infusions into the AUC compartment"
  )
  # infusions into the PK compartment are fine
  expect_silent(mrgsim_df(mod, ev(amt = 10, rate = 5, cmt = 1), end = 2))
})
