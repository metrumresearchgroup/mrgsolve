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
Sys.setenv(R_TESTS="")
options("mrgsolve_mread_quiet"=TRUE)

context("test-devtran-equivalence")

# Compares simulation output against stored reference values; see
# helper-devtran-scenarios.R and inst/maintenance/devtran-reference.R.
# Results can differ in the last few bits across compilers and platforms,
# so the default tolerance is small but not zero. Set
# MRGSOLVE_DEVTRAN_EXACT=yes to require bit-identical output (use this for
# A/B checks on one machine when changing DEVTRAN).
exact <- identical(Sys.getenv("MRGSOLVE_DEVTRAN_EXACT"), "yes")
tol <- if(exact) 0 else 1e-6

ref_file <- test_path("ref", "devtran-equivalence.rds")

test_that("simulation output matches stored reference", {
  skip_if_not(file.exists(ref_file))
  ref <- readRDS(ref_file)
  mod <- devtran_scenario_model()
  sc <- devtran_scenarios()
  expect_identical(names(sc), names(ref))
  for(name in names(sc)) {
    out <- devtran_scenario_run(mod, sc[[name]])
    expect_identical(dim(out), dim(ref[[name]]), label = name)
    expect_identical(colnames(out), colnames(ref[[name]]), label = name)
    expect_equal(out, ref[[name]], tolerance = tol, label = name)
  }
})

test_that("scenarios are sensitive to recsort", {
  mod <- devtran_scenario_model()
  sc <- devtran_scenarios()
  a <- devtran_scenario_run(mod, sc[["bolus-recsort1"]])
  b <- devtran_scenario_run(mod, sc[["bolus-recsort3"]])
  expect_false(isTRUE(all.equal(a, b)))
})
