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

code_touch_funs_counters <- '
$CMT NID IDN NROW ROWN IROWN INROW
$MAIN
NID_0 = self.nid;
IDN_0 = self.idn;
NROW_0 = self.nrow;
ROWN_0 = self.rown;
IROWN_0 = self.irown;
INROW_0 = self.inrow;
'

test_that("counters look like one subject with one row when touching funs", {
  mod <- mcode("test-touch-funs-counters", code_touch_funs_counters)
  init <- touch_funs(mod, keep_pointers = FALSE)$init
  expect_equal(
    init,
    c(NID = 1, IDN = 0, NROW = 1, ROWN = 0, IROWN = 0, INROW = 1)
  )
})

code_touch_funs_self <- '
$CMT SYSOFF SIG1 SIG2 SIG3
$SIGMA 0.1 0.2
$MAIN
SYSOFF_0 = self.SYSTEMOFF;
SIG1_0 = self.SIGMA[0];
SIG2_0 = self.SIGMA[1];
SIG3_0 = self.SIGMA[2];
'

test_that("other self members are set when touching funs", {
  mod <- mcode("test-touch-funs-self", code_touch_funs_self)
  init <- touch_funs(mod, keep_pointers = FALSE)$init
  expect_equal(init, c(SYSOFF = 0, SIG1 = 0.1, SIG2 = 0.2, SIG3 = 0))
})

rm(code_touch_funs_counters, code_touch_funs_self)
