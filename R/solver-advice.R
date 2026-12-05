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
  ),
  loosen = paste(
    "Outputs barely change with looser tolerances; use update() (or",
    "custom_rtol() and custom_atol()) to loosen them and simulate faster."
  ),
  tolerance = paste(
    "Use update() to tighten rtol and atol for all compartments, or",
    "custom_rtol() and custom_atol() for single compartments; then check",
    "again with solver_advice(tol_check = TRUE)."
  )
)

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
#' @param tol_check if `TRUE`, simulate again with the same inputs and with
#' `rtol` and `atol` multiplied by each value in `tol_mult`, and report how
#' much the outputs change (see Details).
#' @param tol_mult multipliers for `rtol` and `atol` when `tol_check` is
#' `TRUE`; values below 1 tighten the tolerances and values above 1 loosen
#' them. The default checks tolerances 10 times tighter and 10 times looser.
#'
#' @return An object of class `mrgsolveradvice`, a list with
#' - `findings`: a data frame with one row per finding and columns `level`
#'   (`"warning"`, `"note"`, or `"info"`), `topic`, `finding`, and
#'   `suggestion` (what to do and which mrgsolve functions do it, or `NA`)
#' - `tol_check`: when `tol_check` is `TRUE`, a data frame with one row per
#'   output per alternate tolerance: the tolerance multiplier (`mult`), the
#'   output name, the largest absolute difference from the run with the
#'   model's tolerances (`max_diff`), the output's scale (largest absolute
#'   value), the difference relative to that scale (`rel_diff`), and the `ID`
#'   and `time` where the largest difference happened; otherwise `NULL`
#' - `tol_runs`: when `tol_check` is `TRUE`, a data frame with one row per
#'   run, including the model's own tolerances (`mult` 1): total solver steps
#'   (`steps`, when solver statistics are available), the largest relative
#'   difference from the model's tolerances and where it happened, and an
#'   `error` message if the run failed; otherwise `NULL`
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
#' - `tolerance` (only with `tol_check = TRUE`): the model is simulated
#'   with the inputs used by [stiffness()], once with its own tolerances and
#'   once with `rtol` and `atol` multiplied by each value in `tol_mult`. Like
#'   [stiffness()], all runs are without random effects (see the Random
#'   effects section in [stiffness()]), so differences reflect only the
#'   change in tolerances. Each alternate run is compared with the run at the
#'   model's tolerances: for each compartment and captured output, the
#'   largest difference is divided by the output's largest absolute value,
#'   and the largest of these is reported, with the change in total solver
#'   steps when solver statistics are available. One finding is reported per
#'   alternate run:
#'   - tighter tolerances (multiplier below 1) show how accurate the
#'     current tolerances are: a warning when outputs change by at least 1%,
#'     a note when they change by at least 0.1%, and information otherwise;
#'     a failed run is a warning.
#'   - looser tolerances (multiplier above 1) show whether the tolerances
#'     could be loosened to simulate faster: always information, with a
#'     suggestion to loosen them when outputs change by less than 0.1% and
#'     solver steps drop by at least 10%.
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
#' # Simulate again with 10x tighter tolerances and compare
#' # Check tolerances 10x tighter and 10x looser
#' solver_advice(st, tol_check = TRUE)
#'
#' # Saturable clearance with a small KM makes the system stiff
#' st <- stiffness(param(mod, VMAX = 10, KM = 0.01), events = dose, end = 168)
#'
#' solver_advice(st)
#' }
#'
#' @seealso [stiffness()]
#' @md
#' @export
solver_advice <- function(x, tol_check = FALSE, tol_mult = c(0.1, 10)) {
  if(!inherits(x, "mrgstiff")) {
    abort("`x` must be the result of stiffness().")
  }
  ok <- is.numeric(tol_mult) && length(tol_mult) > 0 && 
    all(is.finite(tol_mult) & tol_mult > 0)
  if(!ok) {
    abort("`tol_mult` must be one or more positive numbers.")
  }
  tol_mult <- setdiff(tol_mult, 1)
  if(isTRUE(tol_check) && length(tol_mult) == 0) {
    abort("`tol_mult` needs at least one value other than 1.")
  }
  mod <- x$sim@mod
  s <- x$system
  cmt <- Cmt(mod)
  tol <- solver_tolerances(mod)
  has_solver <- all(c("meth", "work", "limiting_cmt") %in% names(s))

  ans <- list()
  add <- function(level, topic, finding, suggestion = NA_character_) {
    ans[[length(ans) + 1]] <<- data.frame(
      level = level, topic = topic, finding = finding, suggestion = suggestion,
      stringsAsFactors = FALSE
    )
  }
  fmt <- function(x) format(signif(x, 3), scientific = abs(x) < 1e-3 & x != 0)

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
    if(tol$atol[j] / typical <= 1e-3) next
    new_atol <- signif(1e-3 * typical, 1)
    atol_flagged <- c(atol_flagged, cmt[j])
    add(
      "note", "atol",
      paste0(
        cmt[j], " has typical amounts around ", fmt(typical), "; its atol (",
        fmt(tol$atol[j]), ") is ", fmt(100 * tol$atol[j] / typical),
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

  # Empirical check: simulate again with tighter and looser tolerances
  checked <- NULL
  if(isTRUE(tol_check)) {
    checked <- tol_compare(x, tol_mult)
    runs <- checked$runs
    base_steps <- runs$steps[runs$mult == 1]
    describe <- function(m) {
      if(m < 1) paste0(fmt(1 / m), "x tighter") else paste0(fmt(m), "x looser")
    }
    for(k in which(runs$mult != 1)) {
      r <- runs[k, ]
      what <- describe(r$mult)
      if(!is.na(r$error)) {
        add(
          if(r$mult < 1) "warning" else "info", "tolerance",
          paste0("simulating with tolerances ", what, " failed: ", r$error),
          advice_pointers[["maxsteps"]]
        )
        next
      }
      finding <- paste0(
        "with tolerances ", what, ", outputs change by at most ",
        fmt(100 * r$rel_diff), "% of their scale",
        if(r$rel_diff > 0) {
          paste0(" (", r$output, ", ID ", r$ID, " at time ", fmt(r$time), ")")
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
        if(level != "info") suggestion <- advice_pointers[["tolerance"]]
      } else {
        # whether the tolerances could be loosened to save work
        level <- "info"
        fewer <- is.na(r$steps) || is.na(base_steps) || 
          r$steps <= 0.9 * base_steps
        suggestion <- NA_character_
        if(r$rel_diff < 1e-3 && fewer) suggestion <- advice_pointers[["loosen"]]
      }
      add(level, "tolerance", finding, suggestion)
    }
  }

  ans <- do.call(rbind, ans)
  ans <- ans[order(match(ans$level, c("warning", "note", "info"))), , drop = FALSE]
  rownames(ans) <- NULL
  structure(
    list(findings = ans, tol_check = checked$table, tol_runs = checked$runs),
    class = "mrgsolveradvice"
  )
}

# Simulate the stiffness() inputs with the model's tolerances and with 
# tolerances (rtol and atol) multiplied by each of `mult`, and compare each 
# alternate run with the run at the model's tolerances. The model in x$sim is 
# already without random effects (see stiffness()). Returns a list with
# - `runs`: one row per run (mult 1 is the model's tolerances): solver steps 
#   (when available), the largest relative difference from mult 1, the output, 
#   ID, and time where it happened, and an error message if the run failed
# - `table`: one row per output per alternate run, largest difference first
tol_compare <- function(x, mult) {
  base <- x$sim@mod
  mults <- sort(unique(c(1, mult)))
  run <- function(m) {
    mod <- base
    mod@rtol <- base@rtol * m
    mod@atol <- base@atol * m
    if(base@itol > 1) {
      mod@vec_rtol <- base@vec_rtol * m
      mod@vec_atol <- base@vec_atol * m
    }
    out <- tryCatch(
      do.call(mrgsim, c(list(mod), x$args)),
      error = function(e) conditionMessage(e)
    )
    if(is.character(out)) out else as.data.frame(out)
  }
  sims <- lapply(mults, run)
  a <- sims[[which(mults == 1)]]
  if(is.character(a)) {
    abort(c("simulating with the model's tolerances failed.", x = a))
  }
  outputs <- unlist(outvars(base), use.names = FALSE)
  outputs <- setdiff(intersect(outputs, names(a)), solver_captures$capture)
  steps <- function(d) {
    if(is.character(d) || !"solver_nst" %in% names(d)) return(NA_real_)
    sum(solver_work(d), na.rm = TRUE)
  }
  
  tabs <- list()
  runs <- lapply(seq_along(mults), function(k) {
    b <- sims[[k]]
    row <- data.frame(
      mult = mults[k], steps = steps(b), rel_diff = NA_real_, 
      output = NA_character_, ID = NA_real_, time = NA_real_, 
      error = if(is.character(b)) b else NA_character_,
      stringsAsFactors = FALSE
    )
    if(mults[k] == 1 || is.character(b)) return(row)
    tab <- do.call(rbind, lapply(outputs, function(v) {
      d <- abs(b[[v]] - a[[v]])
      scale <- max(abs(a[[v]]), na.rm = TRUE)
      i <- which.max(d)
      if(length(i) == 0) i <- 1
      data.frame(
        mult = mults[k],
        output = v,
        max_diff = d[i],
        scale = scale,
        rel_diff = if(is.finite(scale) && scale > 0) d[i] / scale else 0,
        ID = a$ID[i],
        time = a$time[i],
        stringsAsFactors = FALSE
      )
    }))
    if(is.null(tab) || nrow(tab) == 0) {
      row$rel_diff <- 0
      return(row)
    }
    tab <- tab[order(-tab$rel_diff), , drop = FALSE]
    tabs[[length(tabs) + 1]] <<- tab
    row$rel_diff <- tab$rel_diff[1]
    row$output <- tab$output[1]
    row$ID <- tab$ID[1]
    row$time <- tab$time[1]
    row
  })
  runs <- do.call(rbind, runs)
  rownames(runs) <- NULL
  table <- do.call(rbind, tabs)
  if(!is.null(table)) rownames(table) <- NULL
  list(runs = runs, table = table)
}

#' @export
print.mrgsolveradvice <- function(x, ...) {
  f <- x$findings
  cat("Solver advice (", nrow(f), " finding", if(nrow(f) != 1) "s", ")\n\n", sep = "")
  for(i in seq_len(nrow(f))) {
    if(i > 1) cat("---\n")
    head <- paste0("[", f$level[i], "] ", f$topic[i], ": ", f$finding[i])
    cat(strwrap(head, width = 80), sep = "\n")
    if(!is.na(f$suggestion[i])) {
      cat(strwrap(f$suggestion[i], width = 80), sep = "\n")
    }
  }
  if(!is.null(x$tol_runs)) {
    cat("\nTolerance check: x$tol_runs (by run), x$tol_check (by output)\n")
  }
  invisible(x)
}

#' @method as.data.frame mrgsolveradvice
#' @export
as.data.frame.mrgsolveradvice <- function(x, row.names = NULL, optional = FALSE,
                                          ...) {
  x$findings
}
