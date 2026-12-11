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

# Captures recognized by stiffness(): capture name in the model and the 
# solverstats field it holds (also the column name in stiffness() output)
solver_captures <- data.frame(
  capture = c("solver_nst", "solver_nje", "solver_meth", "solver_lambda",
              "solver_hlambda", "solver_lim", "solver_h", "solver_tsw"),
  field = c("nst", "nje", "meth", "lambda_est", "hlambda", "limiting_cmt",
            "h", "tsw"),
  stringsAsFactors = FALSE
)

solver_capture_names <- setNames(solver_captures$field, solver_captures$capture)

# Build directory for models compiled with solver statistics; keeps them
# apart from builds without, so both can be loaded at the same time
solver_soloc <- function(soloc) {
  ans <- file.path(soloc, "solverstats")
  if(!dir.exists(ans)) dir.create(ans, recursive = TRUE, showWarnings = FALSE)
  ans
}

# $TABLE code added by mread(solver = TRUE); braces keep solver_stats local
solverstats_table <- function() {
  c(
    "// solver statistics",
    "{",
    "mrgsolve::solverstats solver_stats = self.solver();",
    sprintf(
      "capture %s = solver_stats.%s;",
      solver_captures$capture,
      solver_captures$field
    ),
    "}"
  )
}

# Add solver statistics code to a parsed model when requested through
# mread(solver = TRUE)
add_solverstats <- function(spec, solver = FALSE) {
  if(!isTRUE(solver)) return(spec)
  code <- unlist(spec, use.names = FALSE)
  reserved <- c(solver_captures$capture, "solver_stats")
  used <- reserved[vapply(reserved, function(name) {
    any(grepl(paste0("\\b", name, "\\b"), code))
  }, TRUE)]
  if(length(used) > 0) {
    abort(
      "the model uses names reserved for solver statistics.",
      body = setNames(used, rep("x", length(used)))
    )
  }
  # Only the first $TABLE block is scanned for captures, so add the code
  # there; block names are upper case and $POST / $ERROR are already
  # renamed to TABLE by mread()
  tab <- which(names(spec) == "TABLE")
  if(length(tab)) {
    spec[[tab[1]]] <- c(solverstats_table(), spec[[tab[1]]])
  } else {
    spec <- c(spec, list(TABLE = solverstats_table()))
  }
  spec
}

# Simulation used by stiffness() and tol_check(): a single
# individual dosed with `events`, without random effects, with every
# compartment and capture in the output and unrounded states; simulation
# settings (end, delta, add, ...) come from the model; `caller` names the
# function in error messages.
# Returns a list with the simulation (`sim`) and the arguments other than 
# the model that were passed to mrgsim() (`args`), so it can be repeated 
# with a modified model.
stiffness_sim <- function(x, events, caller) {
  if(!is.mrgmod(x)) mod_first()

  if(x@advan != 13) {
    abort("the model must be an ODE model (advan 13).")
  }
  if(neq(x) == 0) {
    abort("the model has no compartments.")
  }
  if(!is.null(events) && !is.ev(events)) {
    abort("`events` must be an event object; see ev().")
  }

  xs <- update(x, outvars = c(Cmt(x), x@capture), digits = -1)
  xs <- zero_re(xs)
  args <- list(carry_out = "evid")
  if(!is.null(events)) args[["events"]] <- events
  sim <- do.call(mrgsim, c(list(xs), args))

  if(length(unique(sim@data$ID)) > 1) {
    abort(paste0(caller, " simulates a single individual; `events` has more than one ID."))
  }
  list(sim = sim, args = args)
}

#' Assess stiffness in an ODE model
#'
#' @description
#' This function, its output, and solver statistics (`mread(..., solver =
#' TRUE)` and `self.solver()`) are experimental;
#' they may change or be removed at any time without notice.
#'
#' Simulates a single individual, then estimates the Jacobian of the ODE
#' system at each output time and summarizes its eigenvalues: how fast the fastest
#' and slowest processes are, how stiff the system is over a time horizon,
#' and which compartments are involved. This is meant as a practical
#' diagnostic to understand when a model gets into numerical trouble and
#' which compartments are responsible, not as a rigorous analysis.
#'
#' @param x a model object.
#' @param events an event object (see [ev()]) with dosing for a single
#' individual.
#' @param ... arguments passed to [update()] to change the model before
#' simulating, such as `end`, `delta`, `add`, or tolerances.
#' @param horizon the time span of interest, used to compute the stiffness
#' `index`; defaults to the largest dosing interval (`ii`) in `events`, or
#' the last output time.
#' @param zero_tol eigenvalues with absolute real part at or below this
#' value are ignored when finding `lambda_min`.
#' @param pert perturbation factor for the finite-difference Jacobian: compartment `j`
#' is perturbed by `pert * max(abs(y[j]), atol[j] / rtol[j])`, where `atol`
#' and `rtol` are the model's ODE solver tolerances (per compartment when
#' custom tolerances are set); `atol[j] / rtol[j]` is kept between `1e-6` and
#' `1`.
#' @param jacobian if `TRUE`, add the Jacobian matrix at each record to
#' the result as the list-column `jacobian`; the default is `FALSE`.
#'
#' @return A tibble of class `mrgstiff` with one row per assessed record
#' (see Details). The list-column `eigen` holds the eigenvalues at each
#' record. The simulated output (`mrgsims` object, without random effects)
#' and the horizon used for `index` are kept as the attributes `sim` and
#' `horizon`.
#'
#' @details
#'
#' Rates are eigenvalues of the Jacobian, in units of 1/time.
#'
#' Columns in the result:
#' - `lambda_max`: the fastest decay rate, `max(abs(Re(lambda)))`
#' - `lambda_min`: the slowest non-zero decay rate
#' - `ratio`: `lambda_max / lambda_min`
#' - `index`: `lambda_max * horizon`; roughly how many of the fastest time
#'   constants fit in the horizon; values above 1000 are taken to indicate a
#'   stiff system (this is the rule used in the statement made by `print()`)
#' - `growth`: `max(Re(lambda))`; a positive value means some process is
#'   growing rather than decaying
#' - `osc`: largest imaginary part; non-zero means oscillating processes
#' - `fast_cmt`, `fast_p`: the compartment most involved in the fastest
#'   process, and its share of that process (0 to 1)
#' - `jacobian`: (when `jacobian = TRUE`) a list-column with the Jacobian
#'   matrix at the record,
#'   `J[i,j] = d(dxdt_i)/d(y_j)`, estimated by forward differences (see
#'   `pert`); rows and columns are named by compartment
#' - `eigen`: a list-column with one tibble per record, one row per
#'   eigenvalue, ordered fastest to slowest (see below)
#'
#' Columns in each `eigen` tibble:
#' - `mode`: 1 for the fastest process (largest `abs(re)`) at that time,
#'   then slower ones; modes are ordered at each time separately, so the
#'   same `mode` number can refer to different processes at different times
#' - `re`, `im`: real and imaginary parts of the eigenvalue; oscillating
#'   processes appear as a pair with `im` of opposite sign
#' - `rate`: `abs(re)`
#' - `cmt`, `p`: the compartment most involved in the process, and its share
#'   of that process
#'
#' Participation values (`fast_cmt`, `fast_p`, and
#' `cmt` and `p` in `eigen`) are
#' `NA` when the eigenvectors can't be separated (for example, when two
#' processes have exactly the same rate).
#'
#' **Solver statistics**. To see what the ODE solver is doing, build the 
#' model with `mread(..., solver = TRUE)` (or `mcode()`). This adds code
#' to `$TABLE` that 
#' captures solver statistics, and `stiffness()` adds them to the result:
#' 
#' - `nst`: solver steps since the last restart (the solver restarts at 
#'   every dose)
#' - `nje`: Jacobian evaluations (only with the stiff method)
#' - `meth`: method used on the last step; 1 = non-stiff (Adams), 
#'   2 = stiff (BDF)
#' - `lambda_est`: the solver's own estimate of the largest eigenvalue
#' - `hlambda`: step size times `lambda_est`
#' - `limiting_cmt`: the compartment with the largest error on the last 
#'   step, i.e. the one limiting the step size
#' - `h`: the last step size
#' - `tsw`: time of the last switch between methods
#'
#' The captures are named `solver_nst`, `solver_nje`, `solver_meth`, 
#' `solver_lambda`, `solver_hlambda`, `solver_lim`, `solver_h`, and 
#' `solver_tsw`. Models can also capture any of these themselves with
#' `self.solver()` in `$TABLE`, e.g.
#' `capture solver_nst = self.solver().nst;`. A warning is issued for
#' captures that start with `solver_` but aren't recognized. When `nst` is
#' captured, `work` is also added: the number of solver steps taken since
#' the previous output record. The solver restarts at every dose, so `work`
#' undercounts in an interval that contains a dose.
#'
#' **Single individual**. One individual is simulated with the parameters
#' in the model (use [param()] to change them) and without random effects:
#' all `ETA`s and `EPS`s are zero. To look at another set of parameters,
#' update the model and call `stiffness()` again.
#'
#' **Output times**. Every observation record in the simulation is assessed,
#' so the times come from the model's time grid (see [stime()]). To assess
#' at other times, change the grid with `update(mod, end = , delta = , add =
#' )` or pass those arguments through `...`. Output is never rounded:
#' `digits` is ignored.
#'
#' **Limitations**. The Jacobian is evaluated from the simulated state at
#' each output record, outside the simulation. Model state that depends on
#' earlier records (for example, variables in `$GLOBAL` that are updated as
#' the simulation runs) is not reproduced. Only observation records are
#' assessed.
#'
#' @examples
#' mod <- house()
#'
#' st <- stiffness(mod, events = ev(amt = 100), end = 24)
#'
#' st
#'
#' st$eigen[[1]]
#'
#' @md
#' @export
stiffness <- function(x, events = NULL, ..., horizon = NULL,
                      zero_tol = 1e-8, pert = 1e-8, jacobian = FALSE) {

  if(!is.mrgmod(x)) mod_first()
  x <- update(x, ...)
  setup <- stiffness_sim(x, events, "stiffness()")
  sim <- setup$sim
  cmt <- Cmt(x)

  df <- as.data.frame(sim)
  df$ID <- NULL

  # Likely typos in solver captures; these would otherwise be ignored
  unknown <- setdiff(
    grep("^solver_", x@capture, value = TRUE),
    solver_captures$capture
  )
  if(length(unknown) > 0) {
    warn(c(
      "some captures look like solver statistics but aren't recognized:",
      setNames(unknown, rep("x", length(unknown))),
      i = paste0("recognized names: ",
                 paste0(solver_captures$capture, collapse = ", ")),
      i = "build with `mread(..., solver = TRUE)` to capture all of them."
    ))
  }

  # Solver work since the previous record (all records, before filtering)
  if("solver_nst" %in% names(df)) {
    df$solver_work <- solver_work(df)
  }

  rows <- df[df$evid == 0, , drop = FALSE]
  if(nrow(rows) == 0) {
    abort("no observation records to assess.")
  }

  if(is.null(horizon)) {
    ii <- if(is.ev(events)) as.data.frame(events)[["ii"]]
    ii <- ii[!is.na(ii) & ii > 0]
    horizon <- if(length(ii)) max(ii) else max(rows$time)
  }

  y <- as.matrix(rows[, cmt, drop = FALSE])
  storage.mode(y) <- "double"

  # Smallest scale for each compartment's finite-difference step: atol /
  # rtol, using the same tolerances as the ODE solver (custom vectors when
  # itol > 1). Kept at or above 1e-6 so the step doesn't fall below what
  # double precision can resolve against rates of order 1, and at or below
  # 1 (the value with default tolerances) so that tightening rtol or
  # loosening atol never makes the step larger.
  tol <- solver_tolerances(x)
  jac_floor <- tol$atol / tol$rtol
  jac_floor[!(is.finite(jac_floor) & jac_floor > 0)] <- 1
  jac_floor <- pmin(pmax(jac_floor, 1e-6), 1)

  # Returns a list of three numeric matrices with named columns (system,
  # cmt, eigen); compartments are 1-based indices into `cmt` and `row` is
  # a 1-based index into `rows`. Each is turned into a tibble below.
  res <- .Call(
    `_mrgsolve_ODE_STIFFNESS`,
    pointers(x),
    x,
    as.double(rows$time),
    y,
    as.double(pert),
    unname(jac_floor),
    as.double(zero_tol),
    isTRUE(jacobian),
    PACKAGE = "mrgsolve"
  )

  # System summary: one row per assessed record, in the same order as `rows`;
  # eigenvalue rates for the whole system plus the compartment most involved
  # in the fastest process. Solver statistics are added further down.
  s <- res$system
  system <- tibble(
    time = rows$time,
    lambda_max = s[, "lambda_max"],
    lambda_min = s[, "lambda_min"],
    ratio = s[, "ratio"],
    index = s[, "lambda_max"] * horizon,
    growth = s[, "growth"],
    osc = s[, "osc"],
    fast_cmt = cmt[s[, "fast_cmt"]],
    fast_p = s[, "fast_p"]
  )

  # Solver statistics captured by the model
  found <- intersect(names(solver_capture_names), names(rows))
  if(length(found) == 0) {
    inform(
      "for ODE solver statistics, build the model with `mread(..., solver = TRUE)`.",
      .frequency = "once", 
      .frequency_id = "mrgsolve_stiffness_solver"
    )
  }
  for(nm in found) {
    system[[solver_capture_names[[nm]]]] <- rows[[nm]]
  }
  if("solver_work" %in% names(rows)) {
    system[["work"]] <- rows[["solver_work"]]
  }
  if("limiting_cmt" %in% names(system)) {
    lim <- system[["limiting_cmt"]]
    system[["limiting_cmt"]] <- ifelse(lim >= 1, cmt[pmax(lim, 1)], NA_character_)
  }

  # Jacobian at each assessed record (rows and columns are compartments)
  if(isTRUE(jacobian)) {
    system[["jacobian"]] <- lapply(res$jacobian, function(j) {
      dimnames(j) <- list(cmt, cmt)
      j
    })
  }

  # Eigenvalues: one tibble per assessed record with one row per eigenvalue
  # (mode), ordered fastest to slowest (`mode` 1 is the fastest); real and
  # imaginary parts plus the compartment most involved in that mode
  e <- res$eigen
  eigen_df <- tibble(
    mode = as.integer(e[, "mode"]),
    re = e[, "re"],
    im = e[, "im"],
    rate = abs(e[, "re"]),
    cmt = cmt[e[, "cmt"]],
    p = e[, "p"]
  )
  row <- factor(e[, "row"], levels = seq_len(nrow(rows)))
  system[["eigen"]] <- unname(split(eigen_df, row))

  # Keep the jacobian column last
  if(isTRUE(jacobian)) system <- system[, c(setdiff(names(system), "jacobian"), "jacobian")]

  structure(
    system, 
    sim = sim, 
    horizon = horizon, 
    class = c("mrgstiff", class(system))
  )
}

# Stiffness index above which the system is called stiff; a rule of thumb
stiff_index <- 1000

# Statement about the largest stiffness index and whether the system is stiff
stiff_statement <- function(index) {
  index <- suppressWarnings(max(index, na.rm = TRUE))
  if(!is.finite(index)) return("Stiffness could not be determined.")
  fmt <- format(signif(index, 3), scientific = FALSE)
  paste0("Largest index: ", fmt, " (", if(index > stiff_index) "stiff" else "not stiff", ")")
}

# Solver steps taken since the previous record in simulated output with a
# solver_nst column; the count restarts at each dose, so a decrease means a 
# restart and the current count is used
solver_work <- function(df) {
  prev <- c(NA_real_, df$solver_nst[-nrow(df)])
  work <- df$solver_nst - prev
  restart <- !is.na(work) & work < 0
  work[restart] <- df$solver_nst[restart]
  work
}

#' @export
print.mrgstiff <- function(x, n = 6, ...) {
  cat("Model stiffness; horizon:", attr(x, "horizon"), "\n")
  cat("Records assessed:", nrow(x), "\n")
  cat(stiff_statement(x$index), "\n\n")
  print(as_tibble(head(x, n)), ...)
  invisible(x)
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
