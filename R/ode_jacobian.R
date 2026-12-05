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

#' Numerical Jacobian of the model ODE system
#'
#' @description
#' This function is experimental; it may change or be removed at any time
#' without notice.
#'
#' Estimates the Jacobian matrix `J[i,j] = d(dxdt_i)/d(y_j)` of the model
#' differential equations at a single state, by forward differences. The
#' eigenvalues of this matrix describe how quickly each mode of the system
#' changes, and can be used to explore stiffness (see examples).
#'
#' @param x a model object.
#' @param y the state (compartment amounts) at which to evaluate the
#' Jacobian; either a numeric vector with one value per compartment (named
#' or in compartment order) or a single-row data frame with a column for
#' every compartment (e.g. one row of simulated output); if `NULL`, the
#' model initial conditions are used.
#' @param time the time passed to `$MAIN` and `$ODE`.
#' @param eta a numeric vector of `ETA` values; all `ETA`s are zero by default.
#' @param pert perturbation factor; compartment `j` is perturbed by
#' `pert * max(abs(y[j]), atol[j] / rtol[j])`, where `atol` and `rtol` are
#' the model's ODE solver tolerances (per compartment when custom
#' tolerances are set); `atol[j] / rtol[j]` is kept between `1e-6` and `1`.
#' With the default tolerances, this is `pert * max(abs(y[j]), 1)`.
#' Tightening `atol` for a compartment with very small amounts makes its
#' step smaller as well; tolerances never make the step larger.
#'
#' @return A square matrix with one row and column per compartment. The state
#' that was used is attached as attribute `y`.
#'
#' @details
#' `$MAIN` is called at `time` with the state `y` before the Jacobian is
#' evaluated. Infusion rates are added to the derivatives after `$ODE` and
#' don't depend on the state, so they don't affect the Jacobian.
#'
#' @examples
#' mod <- house()
#'
#' J <- ode_jacobian(mod, y = c(GUT = 100, CENT = 50, RESP = 50))
#'
#' J
#'
#' eigen(J)$values
#'
#' out <- mrgsim(mod, events = ev(amt = 100), end = 24)
#'
#' ode_jacobian(mod, y = as.data.frame(out)[10, ], time = out$time[10])
#'
#' @md
#' @export
ode_jacobian <- function(x, y = NULL, time = 0, eta = NULL, pert = 1e-8) {

  if(!is.mrgmod(x)) mod_first()

  if(x@advan != 13) {
    abort("the model must be an ODE model (advan 13).")
  }
  if(neq(x) == 0) {
    abort("the model has no compartments.")
  }
  cmt <- Cmt(x)

  if(is.null(y)) {
    y <- numeric(0)
  } else if(is.data.frame(y)) {
    if(nrow(y) != 1) {
      abort("`y` must have exactly one row when passed as a data frame.")
    }
    miss <- setdiff(cmt, names(y))
    if(length(miss) > 0) {
      abort(
        "`y` is missing compartments.",
        body = paste0("missing: ", paste0(miss, collapse = ", "))
      )
    }
    y <- unlist(y[1, cmt], use.names = FALSE)
  } else {
    if(!is.numeric(y)) {
      abort("`y` must be numeric or a data frame.")
    }
    if(!is.null(names(y))) {
      miss <- setdiff(cmt, names(y))
      if(length(miss) > 0) {
        abort(
          "`y` is missing compartments.",
          body = paste0("missing: ", paste0(miss, collapse = ", "))
        )
      }
      y <- y[cmt]
    }
    if(length(y) != length(cmt)) {
      abort("`y` must have one value per compartment.")
    }
  }

  if(is.null(eta)) eta <- numeric(0)

  out <- .Call(
    `_mrgsolve_ODE_JACOBIAN`,
    pointers(x),
    x,
    as.double(y),
    as.double(time),
    as.double(eta),
    as.double(pert),
    jacobian_floor(x),
    PACKAGE = "mrgsolve"
  )

  ans <- out$jacobian
  dimnames(ans) <- list(cmt, cmt)
  attr(ans, "y") <- setNames(out$y, cmt)
  ans
}

# Smallest scale for each compartment's finite-difference step: atol / rtol,
# using the same tolerances as the ODE solver (vectors when itol > 1). The
# floor is kept at or above `lower` so the step doesn't fall below what
# double precision can resolve against rates of order 1, and at or below
# `upper` (the value with default tolerances) so that tightening rtol or
# loosening atol never makes the step larger.
jacobian_floor <- function(x, lower = 1e-6, upper = 1) {
  tol <- solver_tolerances(x)
  ans <- tol$atol / tol$rtol
  ans[!(is.finite(ans) & ans > 0)] <- 1
  pmin(pmax(ans, lower), upper)
}

# atol and rtol for each compartment as used by the ODE solver: the custom 
# vectors when itol > 1, otherwise the scalar values
solver_tolerances <- function(x) {
  n <- neq(x)
  atol <- rep(x@atol, n)
  rtol <- rep(x@rtol, n)
  if(x@itol > 1 && length(x@vec_atol) == n && length(x@vec_rtol) == n) {
    atol <- x@vec_atol
    rtol <- x@vec_rtol
  }
  list(atol = unname(as.double(atol)), rtol = unname(as.double(rtol)))
}
