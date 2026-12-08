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
#' model is simulated to `time` and the state there is used (see Details).
#' @param time the time passed to `$MAIN` and `$ODE`; when `y` is `NULL`,
#' also the time to simulate to. When `time` isn't passed and `y` has a
#' `time` (or `TIME`) column or element, that value is used; otherwise the
#' default is 0.
#' @param events an event object (see [ev()]) with dosing for a single
#' individual; used only when `y` is `NULL`.
#' @param ... arguments passed to [update()] to change the model before
#' simulating when `y` is `NULL`, as in [stiffness()].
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
#' When `y` is `NULL`, the model is simulated the same way as in
#' [stiffness()]: a single individual dosed with `events`, without random
#' effects, starting at time 0. The state is the one [mrgsim()] reports at
#' `time`, so a dose at that same time has already been given. Without
#' `events`, this is the state that the model's initial conditions reach by
#' `time`.
#'
#' `$MAIN` is called at `time` with the state `y` before the Jacobian is
#' evaluated. Parameters come from the model (use [param()] to change them)
#' and all `ETA`s are zero. Infusion rates are added to the derivatives after `$ODE` and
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
#' # Simulate a dose and use the state at time 6
#' ode_jacobian(mod, time = 6, events = ev(amt = 100))
#'
#' # Same as passing a row of simulated output
#' out <- mrgsim(zero_re(mod), events = ev(amt = 100), end = 24)
#'
#' # time is taken from the row
#' ode_jacobian(mod, y = subset(as.data.frame(out), time == 6))
#'
#' @md
#' @export
ode_jacobian <- function(x, y = NULL, time = 0, events = NULL, ..., 
                         pert = 1e-8) {

  if(!is.mrgmod(x)) mod_first()

  if(x@advan != 13) {
    abort("the model must be an ODE model (advan 13).")
  }
  if(neq(x) == 0) {
    abort("the model has no compartments.")
  }
  cmt <- Cmt(x)

  # Take time from y (e.g. a row of simulated output) when not passed
  if(missing(time) && !is.null(names(y))) {
    one <- !is.data.frame(y) || nrow(y) == 1
    col <- intersect(c("time", "TIME"), names(y))
    if(one && length(col) > 0) time <- y[[col[1]]]
  }

  if(!(is.numeric(time) && length(time) == 1 && is.finite(time))) {
    abort("`time` must be a single number.")
  }
  if(!is.null(y) && (!is.null(events) || ...length() > 0)) {
    abort("`events` and other simulation arguments are only used when `y` is NULL.")
  }

  # y not given: simulate the model and take the state at `time`
  if(is.null(y)) {  
    x <- update(x, ...)
    # Include time 0 so the simulation starts there even without events
    x <- update(x, add = c(0, time, x@add))
    sim <- stiffness_sim(x, events, "ode_jacobian()")
    df <- as.data.frame(sim$sim)
    df <- df[df$evid == 0 & abs(df$time - time) < 1e-8, , drop = FALSE]
    y <- unlist(df[1, cmt], use.names = FALSE)
  } 
  
  # y is a data frame: one row, compartments picked out by name
  if(is.data.frame(y)) {  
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
  } 
  
  # By now, y must be named numeric vector
  if(!is.numeric(y) && is_named(y)) {
    abort("`y` must be numeric or a data frame.")
  }
  
  if(!is.null(names(y))) {
    miss <- setdiff(cmt, names(y))
    if(length(miss)) {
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

  out <- .Call(
    `_mrgsolve_ODE_JACOBIAN`,
    pointers(x),
    x,
    as.double(y),
    as.double(time),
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
