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

# $TABLE code added by the solverstats plugin; braces keep solver_stats local
solverstats_table <- function() {
  c(
    "// solverstats plugin",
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
# mread(solver = TRUE) or $PLUGIN solverstats
add_solverstats <- function(spec, solver = FALSE) {
  plug <- unlist(spec[toupper(names(spec)) == "PLUGIN"], use.names = FALSE)
  in_model <- "solverstats" %in% cvec_cs(plug)
  if(!(isTRUE(solver) || in_model)) return(spec)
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
  if(!in_model) spec <- c(spec, list(PLUGIN = "solverstats"))
  # Only the first $TABLE (or $POST / $ERROR) block is scanned for captures,
  # so add the code there
  tab <- which(toupper(names(spec)) %in% c("TABLE", "POST", "ERROR"))
  if(length(tab) > 0) {
    spec[[tab[1]]] <- c(spec[[tab[1]]], solverstats_table())
  } else {
    spec <- c(spec, list(TABLE = solverstats_table()))
  }
  spec
}

# Simulation used by stiffness() and tol_check(): a single individual 
# dosed with `events`, without random effects, with every compartment and 
# capture in the output; `dots` are passed to mrgsim() and `times` are added 
# to the output times; `caller` names the function in error messages. 
# Returns a list with the simulation (`sim`) and the arguments other than 
# the model that were passed to mrgsim() (`args`), so it can be repeated 
# with a modified model.
stiffness_sim <- function(x, events, dots, times, caller) {
  if(!is.mrgmod(x)) mod_first()

  if(x@advan != 13) {
    abort("the model must be an ODE model (advan 13).")
  }
  if(neq(x) == 0) {
    abort("the model has no compartments.")
  }

  if("digits" %in% names(dots)) {
    abort(paste0("`digits` can't be used with ", caller, "; states must not be rounded."))
  }
  pop <- intersect(c("data", "idata", "nid"), names(dots))
  if(length(pop) > 0) {
    abort(
      paste0(caller, " simulates a single individual; use `events` for dosing."),
      body = setNames(paste0("`", pop, "` can't be used"), rep("x", length(pop)))
    )
  }
  if(!is.null(events) && !is.ev(events)) {
    abort("`events` must be an event object; see ev().")
  }
  dots[["output"]] <- NULL

  xs <- update(x, outvars = c(Cmt(x), x@capture))
  xs <- zero_re(xs)
  dots[["carry_out"]] <- unique(c("evid", cvec_cs(dots[["carry_out"]])))
  if(!is.null(times)) {
    dots[["add"]] <- c(dots[["add"]], times)
  }
  if(!is.null(events)) dots[["events"]] <- events
  sim <- do.call(mrgsim, c(list(xs), dots))

  if(length(unique(sim@data$ID)) > 1) {
    abort(paste0(caller, " simulates a single individual; `events` has more than one ID."))
  }
  list(sim = sim, args = dots)
}

#' Assess stiffness in an ODE model
#'
#' @description
#' This function, its output, and solver statistics (`mread(..., solver =
#' TRUE)`, `$PLUGIN solverstats`, and `self.solver()`) are experimental;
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
#' @param ... other arguments passed to [mrgsim()], such as `end`, `delta`,
#' or `carry_out`; `data`, `idata`, and `nid` can't be used.
#' @param times if supplied, assess only at these times; they are added to
#' the simulation output times, so they need not fall on the output grid.
#' @param horizon the time span of interest, used to compute the stiffness
#' `index`; defaults to the largest dosing interval (`ii`) in `events`, or
#' the last output time.
#' @param zero_tol eigenvalues with absolute real part at or below this
#' value are ignored when finding `lambda_min`.
#' @param pert perturbation factor passed to [ode_jacobian()].
#'
#' @return An object of class `mrgstiff`, a list with
#' - `system`: one row per assessed record (see Details)
#' - `cmt`: one row per compartment per assessed record
#' - `eigen`: one row per eigenvalue per assessed record
#' - `sim`: the simulated output (`mrgsims` object), without random effects
#' - `horizon`: the horizon used for `index`
#' - `args`: the arguments used to simulate (used by [solver_advice()])
#'
#' @details
#'
#' Rates are eigenvalues of the Jacobian, in units of 1/time.
#'
#' Columns in `system`:
#' - `lambda_max`: the fastest decay rate, `max(abs(Re(lambda)))`
#' - `lambda_min`: the slowest non-zero decay rate
#' - `ratio`: `lambda_max / lambda_min`
#' - `index`: `lambda_max * horizon`; roughly how many of the fastest time
#'   constants fit in the horizon; large values (e.g. above 1000) indicate a
#'   stiff system
#' - `growth`: `max(Re(lambda))`; a positive value means some process is
#'   growing rather than decaying
#' - `osc`: largest imaginary part; non-zero means oscillating processes
#' - `fast_cmt`, `fast_p`: the compartment most involved in the fastest
#'   process, and its share of that process (0 to 1)
#'
#' Columns in `cmt`:
#' - `self_rate`: `-J[k,k]`; how fast the compartment turns over if all
#'   other compartments are held fixed
#' - `dom_rate`: the rate of the process the compartment is most involved
#'   in; this accounts for coupling between compartments
#' - `dom_p`: the compartment's share of that process
#' - `fast_p`: the compartment's share of the fastest process
#' - `rank`: 1 for the fastest compartment (by `dom_rate`) at that time
#'
#' Columns in `eigen`:
#' - `mode`: 1 for the fastest process (largest `abs(re)`) at that time,
#'   then slower ones; modes are ordered at each time separately, so the
#'   same `mode` number can refer to different processes at different times
#' - `re`, `im`: real and imaginary parts of the eigenvalue; oscillating
#'   processes appear as a pair with `im` of opposite sign
#' - `rate`: `abs(re)`
#' - `cmt`, `p`: the compartment most involved in the process, and its share
#'   of that process
#'
#' Participation values (`fast_cmt`, `fast_p`, `dom_rate`, `dom_p`, and
#' `cmt` and `p` in `eigen`) are
#' `NA` when the eigenvectors can't be separated (for example, when two
#' processes have exactly the same rate).
#'
#' **Solver statistics**. To see what the ODE solver is doing, build the 
#' model with `mread(..., solver = TRUE)` (or `mcode()`, or add 
#' `$PLUGIN solverstats` to the model). This adds code to `$TABLE` that 
#' captures solver statistics, and `stiffness()` adds them to `system`:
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
#' summary(st)
#'
#' head(st$cmt)
#'
#' head(st$eigen)
#'
#' @seealso [ode_jacobian()]
#' @md
#' @export
stiffness <- function(x, events = NULL, ..., times = NULL, horizon = NULL,
                      zero_tol = 1e-8, pert = 1e-8) {

  setup <- stiffness_sim(x, events, list(...), times, "stiffness()")
  sim <- setup$sim
  args <- setup$args
  cmt <- Cmt(x)

  df <- as.data.frame(sim)
  df$ID <- NULL

  # Likely typos in solver captures; these would otherwise be ignored
  unknown <- setdiff(grep("^solver_", x@capture, value = TRUE),
                     solver_captures$capture)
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

  keep <- df$evid == 0
  if(!is.null(times)) {
    keep <- keep & vapply(df$time, function(t) any(abs(t - times) < 1e-8), TRUE)
  }
  rows <- df[keep, , drop = FALSE]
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

  res <- .Call(
    `_mrgsolve_ODE_STIFFNESS`,
    pointers(x),
    x,
    as.double(rows$time),
    y,
    as.double(pert),
    jacobian_floor(sim@mod),
    as.double(zero_tol),
    PACKAGE = "mrgsolve"
  )

  s <- res$system
  system <- data.frame(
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

  m <- res$cmt
  r <- m[, "row"]
  cmt_df <- data.frame(
    time = rows$time[r],
    cmt = cmt[m[, "cmt"]],
    self_rate = m[, "self_rate"],
    dom_rate = m[, "dom_rate"],
    dom_p = m[, "dom_p"],
    fast_p = m[, "fast_p"],
    rank = as.integer(m[, "rank"])
  )

  e <- res$eigen
  r <- e[, "row"]
  eigen_df <- data.frame(
    time = rows$time[r],
    mode = as.integer(e[, "mode"]),
    re = e[, "re"],
    im = e[, "im"],
    rate = abs(e[, "re"]),
    cmt = cmt[e[, "cmt"]],
    p = e[, "p"]
  )

  structure(
    list(
      system = system, cmt = cmt_df, eigen = eigen_df, sim = sim, 
      horizon = horizon, args = args
    ),
    class = "mrgstiff"
  )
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

#' @method as.data.frame mrgstiff
#' @export
as.data.frame.mrgstiff <- function(x, row.names = NULL, optional = FALSE, ...) {
  x$system
}

#' @export
print.mrgstiff <- function(x, n = 6, ...) {
  cat("Model stiffness; horizon:", x$horizon, "\n")
  cat("Records assessed:", nrow(x$system), "\n\n")
  print(utils::head(x$system, n), ...)
  cat("\nAlso: x$cmt (by compartment), x$eigen (eigenvalues)\n")
  invisible(x)
}

#' Summarize a stiffness assessment
#'
#' @description
#' This function is experimental; it may change or be removed at any time
#' without notice.
#'
#' @param object result from [stiffness()].
#' @param ... not used.
#'
#' @return A list with
#' - `overall`: a one-row data frame with the largest stiffness `index` and
#'   when it occurs, the median `index`, the largest `growth`, and the
#'   compartment most often involved in the fastest process; when solver
#'   statistics were captured, also total solver `work`, the time of the
#'   busiest interval, the fraction of records on the stiff method, and the
#'   compartment most often limiting the step size
#' - `cmt_rank`: each compartment's median rank
#'
#' @md
#' @export
summary.mrgstiff <- function(object, ...) {
  d <- object$system
  overall <- data.frame(
    max_index = max(d$index, na.rm = TRUE),
    time_max_index = d$time[which.max(d$index)],
    median_index = stats::median(d$index, na.rm = TRUE),
    max_growth = max(d$growth, na.rm = TRUE),
    fast_cmt = most_frequent(d$fast_cmt)
  )
  if("work" %in% names(d)) {
    overall$total_work <- sum(d$work, na.rm = TRUE)
    overall$time_max_work <- d$time[which.max(d$work)]
  }
  if("meth" %in% names(d)) {
    overall$frac_stiff <- mean(d$meth == 2)
  }
  if("limiting_cmt" %in% names(d)) {
    overall$limiting_cmt <- most_frequent(d$limiting_cmt)
  }
  rk <- object$cmt[!is.na(object$cmt$rank), , drop = FALSE]
  if(nrow(rk) == 0) {
    cr <- data.frame(cmt = character(0), median_rank = numeric(0))
    return(list(overall = overall, cmt_rank = cr))
  }
  cr <- stats::aggregate(rank ~ cmt, data = rk, FUN = stats::median)
  names(cr)[2] <- "median_rank"
  cr <- cr[order(cr$median_rank), , drop = FALSE]
  rownames(cr) <- NULL
  list(overall = overall, cmt_rank = cr)
}

most_frequent <- function(x) {
  x <- x[!is.na(x)]
  if(!length(x)) return(NA_character_)
  names(which.max(table(x)))
}
