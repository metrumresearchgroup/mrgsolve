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

/**
 * @file jacobian.h
 *
 */

#ifndef MRGSOLVE_JACOBIAN_H
#define MRGSOLVE_JACOBIAN_H

#include <vector>
#include "RcppInclude.h"
#include "odeproblem.h"

void ode_jacobian(odeproblem& prob, double time,
                  const std::vector<double>& y, const double pert,
                  const std::vector<double>& floor, arma::mat& jac);

#endif
