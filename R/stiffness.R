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

#' Assess stiffness in an ODE model
#'
#' @description
#' This function, its output, and solver statistics (`mread(..., solver =
#' TRUE)`, `$PLUGIN solverstats`, and `self.solver()`) are experimental;
#' they may change or be removed at any time without notice.
#'
#' Simulates the model, then estimates the Jacobian of the ODE system at
#' each output time and summarizes its eigenvalues: how fast the fastest
#' and slowest processes are, how stiff the system is over a time horizon,
#' and which compartments are involved. This is meant as a practical
#' diagnostic to understand when a model gets into numerical trouble and
#' which compartments are responsible, not as a rigorous analysis.
#'
#' @inheritParams mrgsim
#' @param x a model object.
#' @param ... other arguments passed to [mrgsim()], such as `end`, `delta`,
#' `nid`, `etasrc`, or `carry_out`.
#' @param times if supplied, assess only at these times; they are added to
#' the simulation output times, so they need not fall on the output grid.
#' @param horizon the time span of interest, used to compute the stiffness
#' `index`; defaults to the largest dosing interval (`ii`) in `events` or
#' `data`, or the last output time.
#' @param by_cmt if `TRUE`, also return results for every compartment.
#' @param zero_tol eigenvalues with absolute real part at or below this
#' value are ignored when finding `lambda_min`.
#' @param pert perturbation factor passed to [ode_jacobian()].
#'
#' @return An object of class `mrgstiff`, a list with
#' - `system`: one row per assessed record (see Details)
#' - `cmt`: one row per compartment per assessed record when
#'   `by_cmt = TRUE`, otherwise `NULL`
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
#' Participation values (`fast_cmt`, `fast_p`, `dom_rate`, `dom_p`) are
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
#' **Random effects**. Results are for the typical individual: the model is
#' simulated with [zero_re()], so all `ETA`s and `EPS`s are zero in both the
#' simulation and the Jacobian. To assess specific individuals, pass `ETA`s
#' in `data` or `idata` with `etasrc = "data"` or `"idata"` (or their `.all`
#' variants); those `ETA`s are used in both, and `EPS`s are still zero. The
#' simulation returned in `sim` is also without random effects. Random
#' numbers drawn in model code (e.g. `simeta()` in `$MAIN`) are not
#' controlled; `$MAIN` is called again when evaluating the Jacobian, so such
#' draws can differ between the simulation and the Jacobian.
#'
#' **Limitations**. The Jacobian is evaluated from the simulated state at
#' each output record, outside the simulation. Parameters come from the
#' model, updated with any `idata` or `data` columns that match parameter
#' names; on records that are not in `data` (e.g. from the output grid), the
#' value from the previous data record is used. Model state that
#' depends on earlier records (for example, variables in `$GLOBAL` that are
#' updated as the simulation runs) is not reproduced. Only observation
#' records are assessed.
#'
#' @examples
#' mod <- house()
#'
#' st <- stiffness(mod, events = ev(amt = 100), end = 24, by_cmt = TRUE)
#'
#' st
#'
#' summary(st)
#'
#' @seealso [ode_jacobian()]
#' @md
#' @export
stiffness <- function(x, data = NULL, idata = NULL, events = NULL, ...,
                      times = NULL, horizon = NULL, by_cmt = FALSE,
                      zero_tol = 1e-8, pert = 1e-8) {

  if(!is.mrgmod(x)) mod_first()

  if(x@advan != 13) {
    abort("the model must be an ODE model (advan 13).")
  }
  if(neq(x) == 0) {
    abort("the model has no compartments.")
  }

  dots <- list(...)
  if("digits" %in% names(dots)) {
    abort("`digits` can't be used with stiffness(); states must not be rounded.")
  }
  dots[["output"]] <- NULL
  etasrc <- if(is.null(dots[["etasrc"]])) "omega" else dots[["etasrc"]]

  cmt <- Cmt(x)
  pars <- names(param(x))

  # Parameters that vary by ID or record come back through carry_out
  carry <- intersect(pars, c(names(data), names(idata)))

  # ETAs come from data / idata when requested; otherwise the typical 
  # individual (ETA = 0) is simulated, so the simulation and the Jacobian 
  # always use the same ETAs
  neta <- nrow(omat(x, make = TRUE))
  eta_from_data <- startsWith(etasrc, "data") || startsWith(etasrc, "idata")
  eta_cols <- character(0)
  if(neta > 0 && eta_from_data) {
    src <- if(startsWith(etasrc, "data")) names(data) else names(idata)
    cand <- c(paste0("ETA", seq_len(neta)), paste0("ET", seq_len(neta)))
    eta_cols <- intersect(cand, src)
  }

  # Simulate with every compartment in the output and without random effects 
  # from OMEGA or SIGMA
  xs <- update(x, outvars = c(cmt, x@capture))
  xs <- if(eta_from_data) zero_re(xs, "sigma") else zero_re(xs)
  user_carry <- cvec_cs(dots[["carry_out"]])
  dots[["carry_out"]] <- unique(c("evid", carry, eta_cols, user_carry))
  if(!is.null(times)) {
    dots[["add"]] <- c(dots[["add"]], times)
  }
  args <- c(list(xs), dots)
  if(!is.null(events)) args[["events"]] <- events
  if(!is.null(data)) args[["data"]] <- data
  if(!is.null(idata)) args[["idata"]] <- idata
  sim <- do.call(mrgsim, args)

  df <- as.data.frame(sim)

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
    ii <- c(
      if(is.ev(events)) as.data.frame(events)[["ii"]],
      if(is.data.frame(data)) data[["ii"]],
      if(is.data.frame(data)) data[["II"]]
    )
    ii <- ii[!is.na(ii) & ii > 0]
    horizon <- if(length(ii)) max(ii) else max(rows$time)
  }

  y <- as.matrix(rows[, cmt, drop = FALSE])
  storage.mode(y) <- "double"

  pm <- matrix(
    unlist(as.list(param(x)), use.names = FALSE),
    nrow = nrow(rows), ncol = length(pars), byrow = TRUE
  )
  colnames(pm) <- pars
  for(p in carry) pm[, p] <- rows[[p]]

  em <- matrix(0, nrow = nrow(rows), ncol = if(length(eta_cols)) neta else 0)
  for(col in eta_cols) {
    em[, as.integer(sub("^ETA?", "", col))] <- rows[[col]]
  }

  res <- .Call(
    `_mrgsolve_ODE_STIFFNESS`,
    pointers(x),
    x,
    as.double(rows$ID),
    as.double(rows$time),
    y,
    pm,
    em,
    as.double(pert),
    jacobian_floor(sim@mod),
    as.double(zero_tol),
    isTRUE(by_cmt),
    PACKAGE = "mrgsolve"
  )

  s <- res$system
  system <- data.frame(
    ID = rows$ID,
    time = rows$time,
    lambda_max = s[, 1],
    lambda_min = s[, 2],
    ratio = s[, 3],
    index = s[, 1] * horizon,
    growth = s[, 4],
    osc = s[, 5],
    fast_cmt = cmt[s[, 6]],
    fast_p = s[, 7]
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

  cmt_df <- NULL
  if(isTRUE(by_cmt)) {
    m <- res$cmt
    r <- m[, 1]
    cmt_df <- data.frame(
      ID = rows$ID[r],
      time = rows$time[r],
      cmt = cmt[m[, 2]],
      self_rate = m[, 3],
      dom_rate = m[, 4],
      dom_p = m[, 5],
      fast_p = m[, 6],
      rank = as.integer(m[, 7])
    )
  }

  structure(
    list(
      system = system, cmt = cmt_df, sim = sim, horizon = horizon, 
      args = args[-1]
    ),
    class = "mrgstiff"
  )
}

# Solver steps taken since the previous record in simulated output with a 
# solver_nst column; the count restarts at each dose and new ID, so a 
# decrease means a restart and the current count is used
solver_work <- function(df) {
  prev <- c(NA_real_, df$solver_nst[-nrow(df)])
  prev[!duplicated(df$ID)] <- NA_real_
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
  if(!is.null(x$cmt)) {
    cat("\nBy compartment:\n")
    print(utils::head(x$cmt, n), ...)
  }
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
#' - `by_id`: per ID, the largest stiffness `index` and when it occurs, the
#'   median `index`, the largest `growth`, and the compartment most often
#'   involved in the fastest process; when solver statistics were captured,
#'   also total solver `work`, the time of the busiest interval, the fraction
#'   of records on the stiff method, and the compartment most often limiting
#'   the step size
#' - `cmt_rank`: when `by_cmt = TRUE`, each compartment's median rank
#'
#' @md
#' @export
summary.mrgstiff <- function(object, ...) {
  s <- object$system
  by_id <- lapply(split(s, s$ID), function(d) {
    ans <- data.frame(
      ID = d$ID[1],
      max_index = max(d$index, na.rm = TRUE),
      time_max_index = d$time[which.max(d$index)],
      median_index = stats::median(d$index, na.rm = TRUE),
      max_growth = max(d$growth, na.rm = TRUE),
      fast_cmt = most_frequent(d$fast_cmt)
    )
    if("work" %in% names(d)) {
      ans$total_work <- sum(d$work, na.rm = TRUE)
      ans$time_max_work <- d$time[which.max(d$work)]
    }
    if("meth" %in% names(d)) {
      ans$frac_stiff <- mean(d$meth == 2)
    }
    if("limiting_cmt" %in% names(d)) {
      ans$limiting_cmt <- most_frequent(d$limiting_cmt)
    }
    ans
  })
  by_id <- do.call(rbind, by_id)
  rownames(by_id) <- NULL
  ans <- list(by_id = by_id, cmt_rank = NULL)
  if(!is.null(object$cmt)) {
    cr <- stats::aggregate(
      rank ~ cmt, data = object$cmt, FUN = stats::median, na.action = stats::na.omit
    )
    names(cr)[2] <- "median_rank"
    cr <- cr[order(cr$median_rank), , drop = FALSE]
    rownames(cr) <- NULL
    ans$cmt_rank <- cr
  }
  ans
}

most_frequent <- function(x) {
  x <- x[!is.na(x)]
  if(!length(x)) return(NA_character_)
  names(which.max(table(x)))
}
