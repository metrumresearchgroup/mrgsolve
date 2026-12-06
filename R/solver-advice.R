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

# What to do for each kind of finding, and the mrgsolve functions that do it
advice_pointers <- c(
  growth = paste(
    "Solver settings won't help; check the model equations and parameters.",
    "ode_jacobian() shows the system at a given time and state."
  ),
  maxsteps = paste(
    "Use update() to increase maxsteps, or add output times (e.g. a smaller",
    "delta) so each interval between records is shorter."
  ),
  atol = paste(
    "Use custom_atol() to set the absolute tolerance for a single",
    "compartment."
  ),
  limiting = paste(
    "If accuracy in this compartment isn't important, use custom_atol() to",
    "loosen its absolute tolerance."
  ),
  stiffness = "Check the maxsteps and limiting findings for signs of trouble.",
  solver = paste(
    "Build the model with solver = TRUE in mread() or mcode(), then rerun",
    "stiffness()."
  )
)

# Pointer for tolerance findings: which tolerance to change, and the 
# functions that change it
tol_pointer <- function(direction = c("tighten", "loosen"), vary) {
  direction <- match.arg(direction)
  tol <- c(rtol = "rtol", atol = "atol", both = "rtol and atol")[[vary]]
  fun <- c(
    rtol = "custom_rtol()", 
    atol = "custom_atol()", 
    both = "custom_rtol() and custom_atol()"
  )[[vary]]
  if(direction == "tighten") {
    paste0(
      "Use update() to tighten ", tol, " for all compartments, or ", fun, 
      " for single compartments; then check again with ",
      "tol_check()."
    )
  } else {
    paste0(
      "Outputs barely change with a looser ", tol, "; use update() (or ", fun, 
      ") to loosen ", if(vary == "both") "them" else "it",
      " and simulate faster."
    )
  }
}

# Format a number for findings text
advice_fmt <- function(x) {
  format(signif(x, 3), scientific = abs(x) < 1e-3 & x != 0)
}

# One finding as a one-row data frame
advice_row <- function(level, topic, finding, suggestion = NA_character_) {
  data.frame(
    level = level, topic = topic, finding = finding, suggestion = suggestion,
    stringsAsFactors = FALSE
  )
}

# Bind findings and sort them: warnings, then notes, then information
bind_findings <- function(rows) {
  if(length(rows) == 0) {
    return(advice_row(character(0), character(0), character(0), character(0)))
  }
  ans <- do.call(rbind, rows)
  ans <- ans[order(match(ans$level, c("warning", "note", "info"))), , drop = FALSE]
  rownames(ans) <- NULL
  ans
}

# Print findings, each finding and its suggestion wrapped at 80 characters
print_findings <- function(f, title) {
  cat(title, " (", nrow(f), " finding", if(nrow(f) != 1) "s", ")\n\n", sep = "")
  for(i in seq_len(nrow(f))) {
    if(i > 1) cat("---\n")
    head <- paste0("[", f$level[i], "] ", f$topic[i], ": ", f$finding[i])
    cat(strwrap(head, width = 80), sep = "\n")
    if(!is.na(f$suggestion[i])) {
      cat(strwrap(f$suggestion[i], width = 80), sep = "\n")
    }
  }
}

#' Suggestions for ODE solver settings
#'
#' @description
#' This function is experimental; it may change or be removed at any time
#' without notice.
#'
#' Looks at the results of [stiffness()] and the solver settings of the
#' model that was simulated, and reports findings with suggested changes to
#' solver settings. Nothing is changed in the model; suggestions are
#' starting points to check, for example by simulating with the suggested
#' settings and comparing the results.
#'
#' @param x result from [stiffness()].
#' @param tol tolerance findings to add to the report: `TRUE` runs
#' [tol_check()] on `x` with its default settings (2 more simulations);
#' `FALSE` (the default) or `NULL` skips them; or pass the result of
#' [tol_check()] for the same [stiffness()] result, e.g. to use other
#' settings.
#'
#' @return An object of class `mrgsolveradvice`, a list with
#' - `findings`: a data frame with one row per finding and columns `level`
#'   (`"warning"`, `"note"`, or `"info"`), `topic`, `finding`, and
#'   `suggestion` (what to do and which mrgsolve functions do it, or `NA`)
#'
#' `as.data.frame()` returns `findings`.
#'
#' @details
#' Findings, and when they are reported:
#'
#' - `growth` (warning): `growth > 0` at some time, i.e. some process is
#'   growing rather than decaying; this usually points to the model or its
#'   parameters, not to solver settings.
#' - `maxsteps` (warning / note): the most solver steps taken between two
#'   output records (`work`) is at least 50% (warning) or 10% (note) of
#'   `maxsteps`, which limits the number of steps between records.
#' - `limiting` (note / info): one compartment limits the solver step size
#'   in at least half of the records (models with more than one
#'   compartment). If accuracy in that compartment isn't important (e.g. a
#'   depot or a cumulative compartment), loosening its `atol` can reduce the
#'   work. This is a note when the `maxsteps` finding is also reported, and
#'   information otherwise.
#' - `atol` (note): a compartment's typical amount (the median of its
#'   amounts within 1000-fold of its peak) is small enough that its `atol` is
#'   more than 0.1% of it, so the solver controls only absolute, not
#'   relative, error in that compartment. The suggested `atol` is 0.1% of the
#'   typical amount.
#' - `stiffness` (info): whether the system is stiff (largest `index` above
#'   1000) and, if so, whether the solver is using its stiff method.
#' - `solver` (info): solver statistics are not available because the model
#'   wasn't built with `mread(..., solver = TRUE)`; `maxsteps` and `limiting`
#'   findings need them.
#' - `tolerance`: findings from [tol_check()], when `tol` is `TRUE` or a
#'   [tol_check()] result. These come from simulating with tighter and looser tolerances,
#'   which is the most direct check of whether the current tolerances are
#'   adequate, and a way to confirm the other suggestions.
#'
#' Tolerances come from the model's `rtol` and `atol`, or the custom
#' per-compartment values when those are in use (see [custom_tol()]).
#'
#' Suggestions don't change the model; they point to the functions that
#' make the change:
#'
#' - [update()]: `maxsteps`, and `rtol` / `atol` for all compartments.
#' - [custom_atol()] and [custom_rtol()]: tolerances for single
#'   compartments.
#' - [mread()] or [mcode()] with `solver = TRUE`: solver statistics.
#' - [ode_jacobian()]: the system at a given time and state, e.g. to look
#'   into a growing process.
#'
#' @examples
#' \donttest{
#' # Two-compartment PK model, built with solver statistics
#' mod <- modlib("pk2cmt", solver = TRUE)
#'
#' dose <- ev(amt = 100, ii = 24, addl = 6)
#'
#' st <- stiffness(mod, events = dose, end = 168)
#'
#' solver_advice(st)
#'
#' # Also check tolerances 10x tighter and 10x looser
#' solver_advice(st, tol = TRUE)
#'
#' # Or run the check with other settings and pass it in
#' tc <- tol_check(st, mult = c(0.01, 100))
#'
#' solver_advice(st, tol = tc)
#'
#' # Saturable clearance with a small KM makes the system stiff
#' st <- stiffness(param(mod, VMAX = 10, KM = 0.01), events = dose, end = 168)
#'
#' solver_advice(st)
#' }
#'
#' @seealso [stiffness()], [tol_check()]
#' @md
#' @export
solver_advice <- function(x, tol = FALSE) {
  if(!inherits(x, "mrgstiff")) {
    abort("`x` must be the result of stiffness().")
  }
  if(isTRUE(tol)) {
    tol <- tol_check(x)
  } else if(is.null(tol) || isFALSE(tol)) {
    tol <- NULL
  } else if(!inherits(tol, "mrgtolcheck")) {
    abort("`tol` must be `TRUE`, `FALSE`, or the result of tol_check().")
  }
  mod <- x$sim@mod
  s <- x$system
  cmt <- Cmt(mod)
  tols <- solver_tolerances(mod)
  has_solver <- all(c("meth", "work", "limiting_cmt") %in% names(s))

  ans <- list()
  add <- function(...) ans[[length(ans) + 1]] <<- advice_row(...)
  fmt <- advice_fmt

  # Growing processes
  grow <- s[!is.na(s$growth) & s$growth > 0, , drop = FALSE]
  if(nrow(grow) > 0) {
    add(
      "warning", "growth",
      paste0(
        "a process is growing (growth > 0) in ", nrow(grow), " of ", nrow(s),
        " records, between time ", fmt(min(grow$time)), " and ",
        fmt(max(grow$time)), "; the largest rate is ", fmt(max(grow$growth)),
        "."
      ),
      advice_pointers[["growth"]]
    )
  }

  # Steps between records compared with maxsteps
  if(has_solver && any(!is.na(s$work))) {
    i <- which.max(s$work)
    frac <- s$work[i] / mod@maxsteps
    if(frac >= 0.1) {
      new_max <- ceiling(2 * max(mod@maxsteps, s$work[i]) / 1000) * 1000
      add(
        if(frac >= 0.5) "warning" else "note", "maxsteps",
        paste0(
          "the solver took up to ", s$work[i], " steps between records ",
          "(at time ", fmt(s$time[i]), "), ", round(100 * frac), "% of ",
          "maxsteps (", mod@maxsteps, "); a maxsteps of ", new_max, 
          " or more would leave room."
        ),
        advice_pointers[["maxsteps"]]
      )
    }
  }

  # Compartments where atol dominates at typical amounts
  sim <- as.data.frame(x$sim)
  atol_flagged <- character(0)
  for(j in seq_along(cmt)) {
    if(!cmt[j] %in% names(sim)) next
    y <- abs(sim[[cmt[j]]])
    y <- y[is.finite(y) & y > 0]
    if(length(y) == 0) next
    # typical amount while the compartment matters: within 1000x of its peak
    y <- y[y >= max(y) * 1e-3]
    typical <- stats::median(y)
    if(tols$atol[j] / typical <= 1e-3) next
    new_atol <- signif(1e-3 * typical, 1)
    atol_flagged <- c(atol_flagged, cmt[j])
    add(
      "note", "atol",
      paste0(
        cmt[j], " has typical amounts around ", fmt(typical), "; its atol (",
        fmt(tols$atol[j]), ") is ", fmt(100 * tols$atol[j] / typical),
        "% of that, so only absolute error is controlled; an atol around ",
        fmt(new_atol), " would control error to about 0.1% of that amount."
      ),
      advice_pointers[["atol"]]
    )
  }

  # Compartment limiting the step size; worth acting on mainly when the 
  # solver is working hard
  work_flagged <- length(ans) > 0 && any(vapply(ans, function(a) {
    a$topic == "maxsteps"
  }, TRUE))
  if(has_solver && length(cmt) > 1) {
    lim <- s$limiting_cmt[!is.na(s$limiting_cmt) & s$meth > 0]
    if(length(lim) > 0) {
      share <- sort(table(lim), decreasing = TRUE)
      top <- names(share)[1]
      frac <- share[[1]] / length(lim)
      if(frac >= 0.5) {
        finding <- paste0(
          top, " limits the solver step size in ", round(100 * frac),
          "% of records."
        )
        # Don't suggest loosening a tolerance the atol finding says to tighten
        if(top %in% atol_flagged) {
          suggestion <- paste0("See the atol finding for ", top, ".")
        } else {
          suggestion <- advice_pointers[["limiting"]]
        }
        add(if(work_flagged) "note" else "info", "limiting", finding, suggestion)
      }
    }
  }

  # Overall stiffness
  max_index <- suppressWarnings(max(s$index, na.rm = TRUE))
  if(is.finite(max_index)) {
    if(max_index > 1000) {
      if(has_solver) {
        frac_stiff <- mean(s$meth[s$meth > 0] == 2)
        add(
          "info", "stiffness",
          paste0(
            "the system is stiff (largest index ", fmt(max_index),
            "); the solver used its stiff method in ", round(100 * frac_stiff),
            "% of records."
          ),
          if(frac_stiff >= 0.5) {
            NA_character_
          } else {
            advice_pointers[["stiffness"]]
          }
        )
      } else {
        add(
          "info", "stiffness",
          paste0(
            "the system is stiff (largest index ", fmt(max_index),
            "); the solver switches to its stiff method automatically."
          )
        )
      }
    } else {
      add(
        "info", "stiffness",
        paste0("the system is not stiff (largest index ", fmt(max_index), ").")
      )
    }
  }

  if(!has_solver) {
    add(
      "info", "solver",
      "solver statistics are not available, so solver work and step size limits weren't checked.",
      advice_pointers[["solver"]]
    )
  }

  # Tolerance findings from tol_check()
  if(!is.null(tol)) {
    ans <- c(ans, split(tol$findings, seq_len(nrow(tol$findings))))
  }

  structure(list(findings = bind_findings(ans)), class = "mrgsolveradvice")
}

#' Check ODE solver tolerances by simulating with alternatives
#'
#' @description
#' This function is experimental; it may change or be removed at any time
#' without notice.
#'
#' Simulates the model with `rtol` and / or `atol` made tighter and looser,
#' and reports how much the outputs and the solver work change. This shows
#' whether the current tolerances are accurate enough, whether they could be
#' loosened to simulate faster, and which tolerance matters.
#'
#' Pass either the result of [stiffness()], which reuses its simulation and
#' inputs, or a model object with the inputs to simulate, which sets up the
#' simulation the same way [stiffness()] does without assessing stiffness.
#'
#' @param x result from [stiffness()] or a model object.
#' @param events for a model object: an event object (see [ev()]) with
#' dosing for a single individual, as in [stiffness()].
#' @param ... for a model object: other arguments passed to [mrgsim()], such
#' as `end` or `delta`, as in [stiffness()]; `data`, `idata`, `nid`, and
#' `digits` can't be used. Not used for a [stiffness()] result.
#' @param times for a model object: times to add to the simulation output,
#' as in [stiffness()].
#' @param mult multipliers for the tolerances; values below 1 tighten them
#' and values above 1 loosen them. The default checks tolerances 10 times
#' tighter and 10 times looser.
#' @param vary which tolerances to change: `"rtol"`, `"atol"`, and / or
#' `"both"` (`rtol` and `atol` together). Each value is checked separately
#' with each multiplier; the default checks `rtol` only. Use
#' `c("rtol", "atol")` to see which one matters.
#'
#' @return An object of class `mrgtolcheck`, a list with
#' - `findings`: a data frame with one row per alternate run and columns
#'   `level` (`"warning"`, `"note"`, or `"info"`), `topic` (`"tolerance"`),
#'   `finding`, and `suggestion` (what to do and which mrgsolve functions do
#'   it, or `NA`); pass the whole result to [solver_advice()] as `tol` to
#'   include these with the other findings (or use
#'   `solver_advice(x, tol = TRUE)` for the default settings)
#' - `summary`: a data frame with one row per run, ordered by `mult`,
#'   including the model's own tolerances (`vary` `"none"`, `mult` 1, `tolerance` `"current"`): which
#'   tolerance was changed (`vary`), the multiplier (`mult`) and a readable
#'   version of it (`tolerance`, e.g. `"10x tighter"`), `log10()` of the
#'   tolerance used on the run (`logTol`; `NA` when `vary` is `"both"`, and
#'   for the model's own tolerances when more than one of `"rtol"`, `"atol"`,
#'   or `"both"` is checked), total solver steps
#'   (`steps`, when solver statistics are available), the largest relative
#'   difference from the model's tolerances across all outputs (the largest
#'   `rel_diff` in `outputs` for that run) and where it happened, and an
#'   `error` message if the run failed
#' - `outputs`: a data frame with one row per output per alternate run:
#'   `vary`, `mult`, `tolerance`, `logTol`, the output name, the largest absolute
#'   difference from the run with the model's tolerances (`max_diff`), the
#'   output's scale (largest absolute value), the difference relative to
#'   that scale (`rel_diff`), and the `time` where the largest difference
#'   happened
#'
#' `as.data.frame()` returns `findings`.
#'
#' @details
#' For a [stiffness()] result, the run at the model's own tolerances is the
#' simulation from [stiffness()]; for a model object, that run is simulated
#' first. The model is then simulated once for each combination of
#' tolerance in `vary` and multiplier in `mult`, so the default makes 2 more
#' simulations. Varying `rtol` and `atol` separately shows which one
#' matters: `rtol` controls error relative to the amount in each
#' compartment, and `atol` controls error when amounts are small. Like
#' [stiffness()], all runs are for a single individual without random
#' effects, so differences reflect only the change in tolerances. When the model uses custom per-compartment tolerances
#' (see [custom_tol()]), those are scaled.
#'
#' Each alternate run is compared with the run at the model's tolerances:
#' for each compartment and captured output, the largest difference is
#' divided by the output's largest absolute value, and the largest of these
#' is reported, with the change in total solver steps when solver statistics
#' are available. One finding is reported per alternate run:
#'
#' - tighter tolerances (multiplier below 1) show how accurate the current
#'   tolerances are: a warning when outputs change by at least 1%, a note
#'   when they change by at least 0.1%, and information otherwise; a failed
#'   run is a warning.
#' - looser tolerances (multiplier above 1) show whether the tolerances could
#'   be loosened to simulate faster: always information, with a suggestion to
#'   loosen them when outputs change by less than 0.1% and solver steps drop
#'   by at least 10%.
#'
#' @examples
#' \donttest{
#' mod <- modlib("pk2cmt", solver = TRUE)
#'
#' st <- stiffness(mod, events = ev(amt = 100, ii = 24, addl = 6), end = 168)
#'
#' tc <- tol_check(st)
#'
#' tc
#'
#' tc$summary
#'
#' # Include the tolerance findings with the other advice
#' solver_advice(st, tol = tc)
#'
#' # Or start from the model, without assessing stiffness
#' tol_check(mod, events = ev(amt = 100, ii = 24, addl = 6), end = 168)
#' }
#'
#' @seealso [solver_advice()], [stiffness()]
#' @md
#' @export
tol_check <- function(x, ...) UseMethod("tol_check")

#' @rdname tol_check
#' @export
tol_check.mrgstiff <- function(x, ..., mult = c(0.1, 10), vary = "rtol") {
  if(...length() > 0) {
    abort("only `mult` and `vary` can be used with a stiffness() result.")
  }
  tol_check_run(x, mult, vary)
}

#' @rdname tol_check
#' @export
tol_check.mrgmod <- function(x, events = NULL, ..., times = NULL,
                             mult = c(0.1, 10), vary = "rtol") {
  setup <- stiffness_sim(x, events, list(...), times, "tol_check()")
  tol_check_run(setup, mult, vary)
}

#' @export
tol_check.default <- function(x, ...) {
  abort("`x` must be the result of stiffness() or a model object.")
}

# Check `mult` and `vary` and compare runs; `x` is a list with the 
# simulation at the model's tolerances (`sim`) and the other arguments 
# passed to mrgsim() (`args`), such as a stiffness() result
tol_check_run <- function(x, mult, vary) {
  ok <- is.numeric(mult) && length(mult) > 0 && all(is.finite(mult) & mult > 0)
  if(!ok) {
    abort("`mult` must be one or more positive numbers.")
  }
  mult <- setdiff(mult, 1)
  if(length(mult) == 0) {
    abort("`mult` needs at least one value other than 1.")
  }
  ok <- is.character(vary) && length(vary) > 0 && 
    all(vary %in% c("rtol", "atol", "both"))
  if(!ok) {
    abort('`vary` must be one or more of "rtol", "atol", or "both".')
  }
  checked <- tol_compare(x, mult, unique(vary))
  runs <- checked$runs
  runs <- runs[order(runs$mult), , drop = FALSE]
  rownames(runs) <- NULL
  structure(
    list(
      findings = tol_findings(checked), 
      summary = runs, 
      outputs = checked$table
    ),
    class = "mrgtolcheck"
  )
}

#' @export
print.mrgtolcheck <- function(x, ...) {
  print_findings(x$findings, "Tolerance check")
  cat("\nDetails: x$summary (by run), x$outputs (by output)\n")
  invisible(x)
}

#' @method as.data.frame mrgtolcheck
#' @export
as.data.frame.mrgtolcheck <- function(x, row.names = NULL, optional = FALSE,
                                      ...) {
  x$findings
}

# Findings from a tolerance comparison (see tol_compare())
tol_findings <- function(checked) {
  ans <- list()
  add <- function(...) ans[[length(ans) + 1]] <<- advice_row(...)
  fmt <- advice_fmt
  runs <- checked$runs
  base_steps <- runs$steps[runs$vary == "none"]
  tol_name <- c(rtol = "rtol", atol = "atol", both = "rtol and atol")
  for(k in which(runs$vary != "none")) {
    r <- runs[k, ]
    what <- paste(tol_name[[r$vary]], gsub(" +", " ", describe_mult(r$mult)))
    if(!is.na(r$error)) {
      add(
        if(r$mult < 1) "warning" else "info", "tolerance",
        paste0("simulating with ", what, " failed: ", r$error),
        advice_pointers[["maxsteps"]]
      )
      next
    }
    finding <- paste0(
      "with ", what, ", outputs change by at most ",
      fmt(100 * r$rel_diff), "% of their scale",
      if(r$rel_diff > 0) {
        paste0(" (", r$output, " at time ", fmt(r$time), ")")
      },
      if(!is.na(r$steps) && !is.na(base_steps)) {
        paste0("; solver steps go from ", base_steps, " to ", r$steps)
      },
      "."
    )
    if(r$mult < 1) {
      # how accurate the current tolerances are
      level <- if(r$rel_diff >= 1e-2) {
        "warning"
      } else if(r$rel_diff >= 1e-3) {
        "note"
      } else {
        "info"
      }
      suggestion <- NA_character_
      if(level != "info") suggestion <- tol_pointer("tighten", r$vary)
    } else {
      # whether the tolerances could be loosened to save work
      level <- "info"
      fewer <- is.na(r$steps) || is.na(base_steps) || 
        r$steps <= 0.9 * base_steps
      suggestion <- NA_character_
      if(r$rel_diff < 1e-3 && fewer) suggestion <- tol_pointer("loosen", r$vary)
    }
    add(level, "tolerance", finding, suggestion)
  }
  bind_findings(ans)
}

# Readable label for a tolerance multiplier: 0.1 -> "10x tighter", 
# 10 -> "10x  looser", 1 -> "current"; "looser" is padded to line up with 
# "tighter" in tables
describe_mult <- function(m) {
  vapply(m, function(x) {
    if(x == 1) return("current")
    k <- format(signif(if(x < 1) 1 / x else x, 3))
    paste0(k, "x ", if(x < 1) "tighter" else " looser")
  }, "")
}

# Simulate the stiffness() inputs (x$sim and x$args) with the tolerances in 
# `vary` ("rtol", "atol", or "both") multiplied by each of 
# `mult`, and compare each alternate run with the run at the model's 
# tolerances, which is x$sim (the model there is already without random 
# effects). Returns a list with
# - `runs`: one row per run (mult 1 is the model's tolerances): solver steps 
#   (when available), the largest relative difference from mult 1, the output 
#   and time where it happened, and an error message if the run failed
# - `table`: one row per output per alternate run, largest difference first
tol_compare <- function(x, mult, vary) {
  base <- x$sim@mod
  mults <- sort(unique(mult))
  scale_tol <- function(m, v) {
    mod <- base
    if(v %in% c("rtol", "both")) {
      mod@rtol <- base@rtol * m
      if(base@itol > 1) mod@vec_rtol <- base@vec_rtol * m
    }
    if(v %in% c("atol", "both")) {
      mod@atol <- base@atol * m
      if(base@itol > 1) mod@vec_atol <- base@vec_atol * m
    }
    mod
  }
  simulate <- function(mod) {
    out <- tryCatch(
      do.call(mrgsim, c(list(mod), x$args)),
      error = function(e) conditionMessage(e)
    )
    if(is.character(out)) out else as.data.frame(out)
  }
  a <- as.data.frame(x$sim)
  outputs <- unlist(outvars(base), use.names = FALSE)
  outputs <- setdiff(intersect(outputs, names(a)), solver_captures$capture)
  steps <- function(d) {
    if(is.character(d) || !"solver_nst" %in% names(d)) return(NA_real_)
    sum(solver_work(d), na.rm = TRUE)
  }
  # log10 of the (scalar) tolerance used on a run; NA when rtol and atol 
  # both change, or for the run at the model's tolerances when more than one 
  # kind of tolerance is checked
  log_tol <- function(v, m) {
    if(v == "none") v <- if(identical(vary, "rtol") || identical(vary, "atol")) vary else "both"
    switch(v, rtol = log10(base@rtol * m), atol = log10(base@atol * m), NA_real_)
  }
  summary_row <- function(v, m, d) {
    data.frame(
      vary = v, mult = m, tolerance = describe_mult(m), logTol = log_tol(v, m),
      steps = steps(d), rel_diff = NA_real_, 
      output = NA_character_, time = NA_real_, 
      error = if(is.character(d)) d else NA_character_,
      stringsAsFactors = FALSE
    )
  }
  
  tabs <- list()
  runs <- list(summary_row("none", 1, a))
  for(v in vary) {
    for(m in mults) {
      b <- simulate(scale_tol(m, v))
      row <- summary_row(v, m, b)
      if(!is.character(b)) {
        tab <- do.call(rbind, lapply(outputs, function(o) {
          d <- abs(b[[o]] - a[[o]])
          scale <- max(abs(a[[o]]), na.rm = TRUE)
          i <- which.max(d)
          if(length(i) == 0) i <- 1
          data.frame(
            vary = v,
            mult = m,
            tolerance = describe_mult(m),
            logTol = log_tol(v, m),
            output = o,
            max_diff = d[i],
            scale = scale,
            rel_diff = if(is.finite(scale) && scale > 0) d[i] / scale else 0,
            time = a$time[i],
            stringsAsFactors = FALSE
          )
        }))
        if(is.null(tab) || nrow(tab) == 0) {
          row$rel_diff <- 0
        } else {
          tab <- tab[order(-tab$rel_diff), , drop = FALSE]
          tabs[[length(tabs) + 1]] <- tab
          row[, c("rel_diff", "output", "time")] <- 
            tab[1, c("rel_diff", "output", "time")]
        }
      }
      runs[[length(runs) + 1]] <- row
    }
  }
  runs <- do.call(rbind, runs)
  rownames(runs) <- NULL
  table <- do.call(rbind, tabs)
  if(!is.null(table)) rownames(table) <- NULL
  list(runs = runs, table = table)
}

#' @export
print.mrgsolveradvice <- function(x, ...) {
  print_findings(x$findings, "Solver advice")
  invisible(x)
}

#' @method as.data.frame mrgsolveradvice
#' @export
as.data.frame.mrgsolveradvice <- function(x, row.names = NULL, optional = FALSE,
                                          ...) {
  x$findings
}
