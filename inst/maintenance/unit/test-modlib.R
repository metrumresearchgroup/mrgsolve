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

context("test-modlib models")

test_that("all modlib models", {
  
  test_lib <- function(x) {
    mod <- mread(x,modlib())
    out <- mrgsim(mod)
    return(list(mod,out))
  }
  
  skip_if(
    Sys.getenv("_MRGSOLVE_SKIP_MODLIB_BUILD_") == "yes",
    message = "skipping modlib builds"
  )
  
  x <- test_lib("pk1cmt")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")
  
  x <- test_lib("pk2cmt")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")
  
  x <- test_lib("pk3cmt")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")
  
  x <- test_lib("pk1")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")
  
  x <- test_lib("pk2")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")
  
  x <- test_lib("pk2expm")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")
  
  x <- test_lib("pk2iv")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")

  x <- test_lib("pk3")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")

  x <- test_lib("pk3iv")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")

  x <- test_lib("irm1")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")
  
  x <- test_lib("irm2")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")
  
  x <- test_lib("irm3")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")
  
  x <- test_lib("irm4")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")
  
  x <- test_lib("effect")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")
  
  x <- test_lib("emax")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")
  
  x <- test_lib("viral1")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")
  
  x <- test_lib("viral2")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")
  
  x <- test_lib("tmdd")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")
  
  x <- test_lib("pred1")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")
  
  x <- test_lib("pbpk")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")
  
  x <- test_lib("1005")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")
      
  x <- test_lib("nm-like")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")
  
  x <- test_lib("evtools")
  expect_is(x[[1]],"mrgmod")
  expect_is(x[[2]],"mrgsims")

})

test_that("pk2iv uses V1 to scale CENT", {
  x <- readLines(file.path(modlib(), "pk2iv.cpp"))
  expect_match(x, "#define CP (CENT/V1)", fixed = TRUE, all = FALSE)
})

test_that("pk3 uses V2 to scale CENT", {
  x <- readLines(file.path(modlib(), "pk3.cpp"))
  expect_match(x, "#define CP (CENT/V2)", fixed = TRUE, all = FALSE)
})

test_that("pk3iv uses V1 to scale CENT", {
  x <- readLines(file.path(modlib(), "pk3iv.cpp"))
  expect_match(x, "#define CP (CENT/V1)", fixed = TRUE, all = FALSE)
})

test_that("parameters with @input tag", {
  mod <- modlib("pk1", compile = FALSE)
  tag <- param_tags(mod)
  expect_equal(tag$name, c("CL", "V", "KA"))
  expect_all_equal(tag$tag, "input")

  mod <- modlib("pk1cmt", compile = FALSE)
  tag2 <- param_tags(mod)
  expect_equal(tag$name, tag2$name)
  expect_all_equal(tag$tag, "input")

  mod <- modlib("pk2", compile = FALSE)
  tag <- param_tags(mod)
  expect_equal(tag$name, c("CL", "V2", "Q", "V3", "KA"))
  expect_all_equal(tag$tag, "input")

  mod <- modlib("pk2cmt", compile = FALSE)
  tag2 <- param_tags(mod)
  expect_equal(tag$name, tag2$name)
  expect_all_equal(tag$tag, "input")

  mod <- modlib("pk3", compile = FALSE)
  tag <- param_tags(mod)
  expect_equal(tag$name, c("CL", "V2", "Q3", "V3", "Q4", "V4", "KA"))
  expect_all_equal(tag$tag, "input")

  mod <- modlib("pk3cmt", compile = FALSE)
  tag2 <- param_tags(mod)
  expect_equal(tag$name, tag2$name)
  expect_all_equal(tag$tag, "input")
})

test_that("pk2expm matches pk2 and AUC is the integral of CP", {
  skip_if(
    Sys.getenv("_MRGSOLVE_SKIP_MODLIB_BUILD_") == "yes",
    message = "skipping modlib builds"
  )
  expm <- mread("pk2expm", modlib())
  cf <- mread("pk2", modlib())
  expect_equal(param(expm), param(cf))
  expect_equal(names(init(expm)), c("EV", "CENT", "PERIPH", "AUC"))
  e <- ev(amt = 100, ii = 12, addl = 3) + ev(amt = 50, cmt = 2, rate = 10, time = 30)
  a <- mrgsim(expm, e, end = 96, delta = 0.5)
  b <- mrgsim(cf, e, end = 96, delta = 0.5)
  expect_equal(a$CP, b$CP, tolerance = 1e-6)
  # AUC to infinity for a single oral dose is dose/CL
  out <- mrgsim(expm, ev(amt = 100), end = 3000, delta = 100)
  expect_equal(out$AUC[nrow(out)], 100/1, tolerance = 1e-5)
  # steady state does not accumulate AUC
  ss <- mrgsim(expm, ev(amt = 100, ii = 12, ss = 1), end = 12)
  expect_equal(ss$AUC[1], 0)
})
