// Copyright (C) 2013 - 2026  Metrum Research Group
//
// This file is part of mrgsolve.
//
// mrgsolve is free software: you can redistribute it and/or modify it
// under the terms of the GNU General Public License as published by
// the Free Software Foundation, either version 2 of the License, or
// (at your option) any later version.
//
// mrgsolve is distributed in the hope that it will be useful, but
// WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.
//
// You should have received a copy of the GNU General Public License
// along with mrgsolve.  If not, see <http://www.gnu.org/licenses/>.

// Coefficients of the Tsitouras 5(4) explicit Runge-Kutta pair (Tsit5): 7
// stages, first same as last (FSAL), with a 4th order continuous extension.
// Tsitouras, Ch. (2011). Runge-Kutta pairs of order 5(4) satisfying only the
// first column simplifying assumption. Computers & Mathematics with
// Applications 62(2), 770-775.
//
// The values agree to double precision with those in SciML/OrdinaryDiffEq.jl
// (lib/OrdinaryDiffEqTsit5/src/tsit_tableaus.jl); they have not been compared
// to the paper. Checked: each row of A sums to its node, and the local error
// of the solution, the embedded solution and the dense output scales as h^6,
// h^5 and h^5 on a nonlinear test system.
//
// C: nodes
// A: stage coefficients, row = stage, column = earlier stage; the last row
//    holds the solution weights
// BT: error weights (solution minus embedded solution)
// R: dense output; row 1 is 1, r12, r13, r14 (times theta), the other rows
//    are r_i2, r_i3, r_i4 (times theta^2)
//
// OrdinaryDiffEq.jl is distributed under the MIT "Expat" License:
//
//   Copyright (c) 2016-2020: ChrisRackauckas, Yingbo Ma, Julia Computing Inc,
//   and other contributors:
//
//   https://github.com/SciML/OrdinaryDiffEq.jl/graphs/contributors
//
//   Permission is hereby granted, free of charge, to any person obtaining a
//   copy of this software and associated documentation files (the "Software"),
//   to deal in the Software without restriction, including without limitation
//   the rights to use, copy, modify, merge, publish, distribute, sublicense,
//   and/or sell copies of the Software, and to permit persons to whom the
//   Software is furnished to do so, subject to the following conditions:
//
//   The above copyright notice and this permission notice shall be included in
//   all copies or substantial portions of the Software.
//
//   THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
//   IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
//   FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
//   AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
//   LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
//   FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
//   DEALINGS IN THE SOFTWARE.

#ifndef TSIT5_COEFS_H
#define TSIT5_COEFS_H

namespace tsit5 {
const double C[7] = {0.0,0.161,0.327,0.9,0.9800255409045097,1.0,1.0};
const double A[7][7] = {
  {0.0,0.0,0.0,0.0,0.0,0.0,0.0},
  {0.161,0.0,0.0,0.0,0.0,0.0,0.0},
  {-0.008480655492356989,0.335480655492357,0.0,0.0,0.0,0.0,0.0},
  {2.8971530571054935,-6.359448489975075,4.3622954328695815,0.0,0.0,0.0,0.0},
  {5.325864828439257,-11.748883564062828,7.4955393428898365,-0.09249506636175525,0.0,0.0,0.0},
  {5.86145544294642,-12.92096931784711,8.159367898576159,-0.071584973281401,-0.028269050394068383,0.0,0.0},
  {0.09646076681806523,0.01,0.4798896504144996,1.379008574103742,-3.290069515436081,2.324710524099774,0.0}
};
const double BT[7] = {-0.001780011052225777,-0.0008164344596567469,0.007880878010261995,-0.1447110071732629,0.5823571654525552,-0.45808210592918697,1.0 / 66.0};
const double R[7][4] = {
  {1.0,-2.763706197274826,2.9132554618219126,-1.0530884977290216},
  {0.13169999999999998,-0.2234,0.1017,0.0},
  {3.9302962368947516,-5.941033872131505,2.490627285651253,0.0},
  {-12.411077166933676,30.33818863028232,-16.548102889244902,0.0},
  {37.50931341651104,-88.1789048947664,47.37952196281928,0.0},
  {-27.896526289197286,65.09189467479366,-34.87065786149661,0.0},
  {1.5,-4.0,2.5,0.0}
};
}

#endif
