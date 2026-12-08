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

# Simulation used by stiffness(), tol_check(), and ode_jacobian(): a single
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
#' @param pert perturbation factor passed to [ode_jacobian()].
#'
#' @return An object of class `mrgstiff`, a list with
#' - `system`: a tibble with one row per assessed record (see Details)
#' - `cmt`: a tibble with one row per compartment per assessed record
#' - `eigen`: a tibble with one row per eigenvalue per assessed record
#' - `sim`: the simulated output (`mrgsims` object), without random effects
#' - `horizon`: the horizon used for `index`
#' - `args`: the arguments used to simulate (used by [tol_check()])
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
#'   constants fit in the horizon; values above 1000 are taken to indicate a
#'   stiff system (this is the rule used in the statement made by `print()`
#'   and [summary.mrgstiff()])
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
#' model with `mread(..., solver = TRUE)` (or `mcode()`). This adds code
#' to `$TABLE` that 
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
#' - `regime`: what limited the step size over the interval (needs `nst`,
#'   `meth`, and `hlambda`): `"bdf"` when the stiff method was in use;
#'   `"stability"` when the non-stiff method was working near its stability
#'   limit (`hlambda` at least 0.2), so a fast process rather than the
#'   tolerances set the step size; `"accuracy"` otherwise, so looser
#'   tolerances would take larger steps. This is a rule of thumb. When most
#'   work is `"stability"`, tolerances won't help much and `fast_cmt` shows
#'   where to look in the model.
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
#' summary(st)
#'
#' head(st$cmt)
#'
#' head(st$eigen)
#'
#' @seealso [ode_jacobian()]
#' @md
#' @export
stiffness <- function(x, events = NULL, ..., horizon = NULL,
                      zero_tol = 1e-8, pert = 1e-8) {

  if(!is.mrgmod(x)) mod_first()
  x <- update(x, ...)
  setup <- stiffness_sim(x, events, "stiffness()")
  sim <- setup$sim
  args <- setup$args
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
    jacobian_floor(sim@mod),
    as.double(zero_tol),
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
  if(all(c("meth", "hlambda", "work") %in% names(system))) {
    system[["regime"]] <- solver_regime(
      system[["meth"]], system[["hlambda"]], system[["work"]]
    )
  }

  # Compartment summary: one row per compartment per assessed record (`row`
  # maps back to `rows`); each compartment's own turnover rate (diagonal of
  # the Jacobian), the process it participates in most, its share of the
  # fastest process, and its rank by speed within the record
  m <- res$cmt
  r <- m[, "row"]
  cmt_df <- tibble(
    time = rows$time[r],
    cmt = cmt[m[, "cmt"]],
    self_rate = m[, "self_rate"],
    dom_rate = m[, "dom_rate"],
    dom_p = m[, "dom_p"],
    fast_p = m[, "fast_p"],
    rank = as.integer(m[, "rank"])
  )

  # Eigenvalues: one row per eigenvalue (mode) per assessed record, ordered
  # fastest to slowest within each record (`mode` 1 is the fastest); real
  # and imaginary parts plus the compartment most involved in that mode
  e <- res$eigen
  r <- e[, "row"]
  eigen_df <- tibble(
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

# Stiffness index above which the system is called stiff; a rule of thumb
stiff_index <- 1000

# Statement about the largest stiffness index and whether the system is stiff
stiff_statement <- function(index) {
  index <- suppressWarnings(max(index, na.rm = TRUE))
  if(!is.finite(index)) return("Stiffness could not be determined.")
  fmt <- format(signif(index, 3), scientific = FALSE)
  paste0("Largest index: ", fmt, " (", if(index > stiff_index) "stiff" else "not stiff", ")")
}

# Step size times the solver's eigenvalue estimate above which the
# non-stiff method is judged to be limited by stability rather than accuracy;
# a rule of thumb (the Adams stability region is small, so h * lambda
# hovers around 0.3 when it is the limit)
stability_hlambda <- 0.2

# What limits the step size over the interval ending at each record:
# "bdf" when the stiff method was in use, "stability" when the non-stiff
# method is working near its stability limit, "accuracy" otherwise; NA
# without work to classify
solver_regime <- function(meth, hlambda, work) {
  ans <- rep("accuracy", length(meth))
  ans[!is.na(hlambda) & hlambda >= stability_hlambda] <- "stability"
  ans[!is.na(meth) & meth == 2] <- "bdf"
  ans[is.na(work) | work <= 0 | is.na(meth) | meth < 1] <- NA_character_
  ans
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
  as.data.frame(x$system)
}

#' @export
print.mrgstiff <- function(x, n = 6, ...) {
  cat("Model stiffness; horizon:", x$horizon, "\n")
  cat("Records assessed:", nrow(x$system), "\n")
  cat(stiff_statement(x$system$index), "\n\n")
  print(head(x$system, n), ...)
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
#' - `statement`: the largest `index` and whether the system is stiff
#'   (`index` above 1000)
#' - `overall`: a one-row tibble with the largest stiffness `index` and
#'   when it occurs, whether the system is `stiff`, the median `index`, the largest `growth`, and the
#'   compartment most often involved in the fastest process; when solver
#'   statistics were captured, also total solver `work`, the time of the
#'   busiest interval, the fraction of records on the stiff method, and the
#'   compartment most often limiting the step size
#' - `cmt_rank`: a tibble with each compartment's median rank
#' - `work_by_regime`: (with solver statistics) a tibble with the solver
#'   `work` and its share of the total in each `regime`
#' - `work_by_cmt`: (with solver statistics) a tibble with the share of
#'   total `work` done in records where the compartment is in the fastest
#'   process (`fast`) and where it limits the step size (`limiting`)
#'
#' The compartment most often limiting the step size (`limiting_cmt` in
#' `overall`) is weighted by `work`, so intervals where the solver worked
#' hard count for more than quiet ones. `stability_work` is the share of
#' work done while the non-stiff method was limited by stability.
#'
#' @md
#' @export
summary.mrgstiff <- function(object, ...) {
  d <- object$system
  overall <- summarise(
    d,
    max_index = max(.data$index, na.rm = TRUE),
    time_max_index = .data$time[which.max(.data$index)],
    median_index = median(.data$index, na.rm = TRUE),
    max_growth = max(.data$growth, na.rm = TRUE),
    fast_cmt = most_frequent(.data$fast_cmt, d[["work"]])
  )
  overall$stiff <- overall$max_index > stiff_index
  if("work" %in% names(d)) {
    overall$total_work <- sum(d$work, na.rm = TRUE)
    overall$time_max_work <- d$time[which.max(d$work)]
  }
  if("meth" %in% names(d)) {
    overall$frac_stiff <- mean(d$meth == 2)
  }
  if("limiting_cmt" %in% names(d)) {
    overall$limiting_cmt <- most_frequent(d$limiting_cmt, d$work)
  }
  work <- NULL
  if("regime" %in% names(d) && any(!is.na(d$regime))) {
    work <- solver_work_summary(d)
    overall$stability_work <- sum(0,
      work$regime$share[work$regime$regime == "stability"]
    )
  }

  cmt_rank <- filter(object$cmt, !is.na(.data$rank))
  cmt_rank <- group_by(cmt_rank, cmt = .data$cmt)
  cmt_rank <- summarise(
    cmt_rank,
    median_rank = median(as.double(.data$rank)),
    .groups = "drop"
  )
  cmt_rank <- arrange(cmt_rank, .data$median_rank)

  ans <- list(
    statement = stiff_statement(d$index), 
    overall = overall, 
    cmt_rank = cmt_rank
  )
  if(!is.null(work)) ans <- c(ans, work)
  ans
}

# Most frequent value of x; with weights, the value with the largest total
# weight (e.g. solver work, so that a busy interval counts for more than a
# quiet one)
most_frequent <- function(x, w = NULL) {
  if(is.null(w) || all(is.na(w)) || sum(w, na.rm = TRUE) <= 0) {
    w <- rep(1, length(x))
  }
  w[is.na(w)] <- 0
  keep <- !is.na(x)
  if(!any(keep)) return(NA_character_)
  tot <- tapply(w[keep], x[keep], sum)
  names(tot)[which.max(tot)]
}

# Where the solver work went: by regime, and by compartment (the fastest
# process and the step size limiter), as shares of the total work
solver_work_summary <- function(d) {
  d <- d[!is.na(d$work) & d$work > 0, , drop = FALSE]
  total <- sum(d$work)
  by_regime <- tapply(d$work, d$regime, sum)
  regime <- tibble(
    regime = names(by_regime),
    work = as.numeric(by_regime),
    share = as.numeric(by_regime) / total
  )
  regime <- regime[order(-regime$work), ]
  cmts <- union(d$fast_cmt, d$limiting_cmt)
  cmts <- cmts[!is.na(cmts)]
  by_cmt <- tibble(
    cmt = cmts,
    fast     = vapply(cmts, \(x) sum(d$work[d$fast_cmt %in% x]), 1) / total,
    limiting = vapply(cmts, \(x) sum(d$work[d$limiting_cmt %in% x]), 1) / total
  )
  by_cmt <- by_cmt[order(-by_cmt$fast, -by_cmt$limiting), ]
  list(work_by_regime = regime, work_by_cmt = by_cmt)
}
