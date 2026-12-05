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
#' `rtol` and `atol` divided by `tol_factor`, and report how much the
#' outputs change (see Details).
#' @param tol_factor factor by which tolerances are tightened when
#' `tol_check` is `TRUE`.
#'
#' @return An object of class `mrgsolveradvice`, a list with
#' - `findings`: a data frame with one row per finding and columns `level`
#'   (`"warning"`, `"note"`, or `"info"`), `topic`, `finding`, and
#'   `suggestion` (what to do and which mrgsolve functions do it, or `NA`)
#' - `tol_check`: when `tol_check` is `TRUE`, a data frame with one row per
#'   output: the output name, the largest absolute difference (`max_diff`),
#'   the output's scale (largest absolute value), the difference relative to
#'   that scale (`rel_diff`), and the `ID` and `time` where the largest
#'   difference happened; otherwise `NULL`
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
#' - `tolerance` (warning / note / info; only with `tol_check = TRUE`): the
#'   model is simulated twice with the inputs used by [stiffness()], once
#'   with its own tolerances and once with tolerances divided by
#'   `tol_factor`, starting from the same random number state so simulated
#'   random effects match. For each compartment and captured output, the
#'   largest difference is divided by the output's largest absolute value.
#'   The largest of these is reported as a warning when it is at least 1%, a
#'   note when it is at least 0.1%, and information otherwise; the change in
#'   total solver steps is included when solver statistics are available.
#'   This is the most direct check of whether the current tolerances are
#'   adequate, and a way to confirm any of the other suggestions.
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
solver_advice <- function(x, tol_check = FALSE, tol_factor = 10) {
  if(!inherits(x, "mrgstiff")) {
    abort("`x` must be the result of stiffness().")
  }
  if(!(is.numeric(tol_factor) && length(tol_factor) == 1 && tol_factor > 1)) {
    abort("`tol_factor` must be a single number greater than 1.")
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

  # Empirical check: simulate again with tighter tolerances
  checked <- NULL
  if(isTRUE(tol_check)) {
    checked <- tol_compare(x, tol_factor)
    f <- format(tol_factor)
    if(!is.null(checked$error)) {
      add(
        "warning", "tolerance",
        paste0(
          "simulating with tolerances tightened by ", f, "x failed: ",
          checked$error
        ),
        advice_pointers[["maxsteps"]]
      )
    } else {
      tab <- checked$table
      top <- tab[1, ]
      rel <- if(nrow(tab) > 0) top$rel_diff else 0
      finding <- paste0(
        "with tolerances tightened by ", f, "x, outputs change by at most ",
        fmt(100 * rel), "% of their scale",
        if(nrow(tab) > 0 && rel > 0) {
          paste0(" (", top$output, ", ID ", top$ID, " at time ",
                 fmt(top$time), ")")
        },
        if(!is.null(checked$work)) {
          paste0(
            "; solver steps went from ", checked$work[1], " to ",
            checked$work[2]
          )
        },
        "."
      )
      level <- if(rel >= 1e-2) "warning" else if(rel >= 1e-3) "note" else "info"
      suggestion <- NA_character_
      if(level != "info") suggestion <- advice_pointers[["tolerance"]]
      add(level, "tolerance", finding, suggestion)
    }
  }

  ans <- do.call(rbind, ans)
  ans <- ans[order(match(ans$level, c("warning", "note", "info"))), , drop = FALSE]
  rownames(ans) <- NULL
  structure(
    list(findings = ans, tol_check = checked$table),
    class = "mrgsolveradvice"
  )
}

# Simulate the stiffness() inputs with the model's tolerances and with
# tolerances divided by `factor`, from the same random number state, and
# compare outputs. Returns a list with `table` (one row per output, largest
# relative difference first), `work` (total solver steps for each run, when
# available), and `error` (message if the tighter simulation failed).
tol_compare <- function(x, factor) {
  base <- x$sim@mod
  tight <- base
  tight@rtol <- base@rtol / factor
  tight@atol <- base@atol / factor
  if(base@itol > 1) {
    tight@vec_rtol <- base@vec_rtol / factor
    tight@vec_atol <- base@vec_atol / factor
  }

  if(!exists(".Random.seed", envir = globalenv())) stats::runif(1)
  seed <- get(".Random.seed", envir = globalenv())
  a <- as.data.frame(do.call(mrgsim, c(list(base), x$args)))
  assign(".Random.seed", seed, envir = globalenv())
  b <- tryCatch(
    do.call(mrgsim, c(list(tight), x$args)),
    error = function(e) conditionMessage(e)
  )
  if(is.character(b)) {
    return(list(table = NULL, work = NULL, error = b))
  }
  b <- as.data.frame(b)

  outputs <- unlist(outvars(base), use.names = FALSE)
  outputs <- setdiff(intersect(outputs, names(a)), solver_captures$capture)
  rows <- lapply(outputs, function(v) {
    d <- abs(a[[v]] - b[[v]])
    scale <- max(abs(b[[v]]), na.rm = TRUE)
    i <- which.max(d)
    if(length(i) == 0) i <- 1
    data.frame(
      output = v,
      max_diff = d[i],
      scale = scale,
      rel_diff = if(is.finite(scale) && scale > 0) d[i] / scale else 0,
      ID = a$ID[i],
      time = a$time[i],
      stringsAsFactors = FALSE
    )
  })
  tab <- do.call(rbind, rows)
  if(is.null(tab)) tab <- data.frame()
  if(nrow(tab) > 0) {
    tab <- tab[order(-tab$rel_diff), , drop = FALSE]
    rownames(tab) <- NULL
  }

  work <- NULL
  if("solver_nst" %in% names(a) && "solver_nst" %in% names(b)) {
    work <- c(sum(solver_work(a), na.rm = TRUE), sum(solver_work(b), na.rm = TRUE))
  }
  list(table = tab, work = work, error = NULL)
}

#' @export
print.mrgsolveradvice <- function(x, ...) {
  f <- x$findings
  cat("Solver advice (", nrow(f), " finding", if(nrow(f) != 1) "s", ")\n\n", sep = "")
  for(i in seq_len(nrow(f))) {
    if(i > 1) cat("---\n\n")
    cat("[", f$level[i], "] ", f$topic[i], ": ", f$finding[i], "\n", sep = "")
    if(!is.na(f$suggestion[i])) {
      cat("\n", f$suggestion[i], "\n", sep = "")
    }
    cat("\n")
  }
  if(!is.null(x$tol_check)) {
    cat("Tolerance check by output: x$tol_check\n")
  }
  invisible(x)
}

#' @method as.data.frame mrgsolveradvice
#' @export
as.data.frame.mrgsolveradvice <- function(x, row.names = NULL, optional = FALSE,
                                          ...) {
  x$findings
}
