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

# Captures recognized by stiffness(), and the names they get in the output
solver_capture_names <- c(
  solver_nst = "nst",
  solver_nje = "nje",
  solver_meth = "meth",
  solver_lambda = "lambda_est",
  solver_hlambda = "hlambda",
  solver_lim = "limiting_cmt",
  solver_h = "h",
  solver_tsw = "tsw"
)

#' Assess stiffness in an ODE model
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
#' - `sim`: the simulated output (`mrgsims` object)
#' - `horizon`: the horizon used for `index`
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
#' **Solver statistics**. Model code can report what the ODE solver is doing
#' by calling `self.solver()` in `$TABLE`. When the model captures any of
#' the following names, they are added to `system`:
#'
#' ```
#' $TABLE
#' mrgsolve::solverstats s = self.solver();
#' capture solver_nst = s.nst;               // steps since last restart
#' capture solver_nje = s.nje;               // Jacobian evaluations
#' capture solver_meth = s.meth;             // 1 = non-stiff, 2 = stiff method
#' capture solver_lambda = s.lambda_est;     // solver's eigenvalue estimate
#' capture solver_hlambda = s.hlambda;       // step size * lambda_est
#' capture solver_lim = s.limiting_cmt;      // compartment limiting step size
#' capture solver_h = s.h;                   // last step size
#' capture solver_tsw = s.tsw;               // time of last method switch
#' ```
#'
#' In `system` these become `nst`, `nje`, `meth`, `lambda_est`, `hlambda`,
#' `limiting_cmt` (as a compartment name), `h`, and `tsw`. When `nst` is
#' captured, `work` is also added: the number of solver steps taken since
#' the previous output record. The solver restarts at every dose, so `work`
#' undercounts in an interval that contains a dose.
#'
#' **Limitations**. The Jacobian is evaluated from the simulated state at
#' each output record, outside the simulation. Parameters come from the
#' model, updated with any `idata` or `data` columns that match parameter
#' names; on records that are not in `data` (e.g. from the output grid), the
#' value from the previous data record is used. `ETA`s are taken from `data`
#' or `idata` when `etasrc` is `"data"` or `"idata"` (or their `.all`
#' variants); otherwise they are zero, and a warning is issued if the model
#' has non-zero `OMEGA` (use [zero_re()] or pass `ETA`s). Model state that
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
#' plot(st)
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

  # ETAs
  omega <- omat(x, make = TRUE)
  neta <- nrow(omega)
  eta_cols <- character(0)
  if(neta > 0) {
    src <- NULL
    if(startsWith(etasrc, "data")) src <- names(data)
    if(startsWith(etasrc, "idata")) src <- names(idata)
    if(!is.null(src)) {
      cand <- c(paste0("ETA", seq_len(neta)), paste0("ET", seq_len(neta)))
      eta_cols <- intersect(cand, src)
    } else if(any(diag(omega) != 0)) {
      warn(c(
        "the model has non-zero OMEGA; ETAs are zero when computing the Jacobian.",
        i = "use zero_re() or pass ETAs with `etasrc = \"data\"` or `\"idata\"`."
      ))
    }
  }

  # Simulate with every compartment in the output
  xs <- update(x, outvars = c(cmt, x@capture))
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

  # Solver work since the previous record (all records, before filtering)
  if("solver_nst" %in% names(df)) {
    prev <- c(NA_real_, df$solver_nst[-nrow(df)])
    prev[!duplicated(df$ID)] <- NA_real_
    work <- df$solver_nst - prev
    restart <- !is.na(work) & work < 0
    work[restart] <- df$solver_nst[restart]
    df$solver_work <- work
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
    list(system = system, cmt = cmt_df, sim = sim, horizon = horizon),
    class = "mrgstiff"
  )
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

#' Plot a stiffness assessment
#'
#' @param x result from [stiffness()].
#' @param what `"cmt"` plots each compartment's `dom_rate` over time (the
#' default when `by_cmt = TRUE`); `"system"` plots `lambda_max`; `"work"`
#' plots solver steps per interval (requires the `solver_nst` capture; see
#' [stiffness()]).
#' @param ... passed to [lattice::xyplot()].
#'
#' @md
#' @method plot mrgstiff
#' @export
plot.mrgstiff <- function(x, what = NULL, ...) {
  if(is.null(what)) what <- if(is.null(x$cmt)) "system" else "cmt"
  what <- match.arg(what, c("system", "cmt", "work"))
  if(what == "cmt") {
    if(is.null(x$cmt)) abort("no compartment results; rerun with `by_cmt = TRUE`.")
    d <- x$cmt[!is.na(x$cmt$dom_rate), , drop = FALSE]
    return(stiff_xyplot(d, "dom_rate", groups = "cmt", ...))
  }
  if(what == "work") {
    if(!"work" %in% names(x$system)) {
      abort("no solver work; capture `solver_nst` in the model (see ?stiffness).")
    }
    d <- x$system[!is.na(x$system$work), , drop = FALSE]
    return(stiff_xyplot(d, "work", logy = FALSE, ...))
  }
  stiff_xyplot(x$system, "lambda_max", ...)
}

# Lattice plot in the style of plot(<mrgsims>); legend on top when there is
# more than one line; one panel per ID when there is more than one ID
stiff_xyplot <- function(data, yvar, groups = NULL, logy = TRUE, ...) {
  data$id_lab <- factor(
    paste("ID", data$ID),
    levels = paste("ID", unique(data$ID))
  )
  rhs <- if(nlevels(data$id_lab) > 1) "time | id_lab" else "time"
  formula <- as.formula(paste(yvar, "~", rhs))
  gr <- if(is.null(groups)) NULL else data[[groups]]
  nline <- if(is.null(gr)) 1 else length(unique(gr))
  key <- FALSE
  if(nline > 1) {
    key <- list(space = "top", columns = nline, lines = TRUE, points = FALSE)
  }
  # lattice evaluates groups in the formula's environment
  environment(formula) <- environment()
  lattice::xyplot(
    formula,
    data = data,
    groups = gr,
    auto.key = key,
    type = "l",
    lwd = 2,
    ylab = yvar,
    as.table = TRUE,
    par.settings = list(superpose.line = list(lwd = 2)),
    scales = list(y = list(log = if(logy) 10 else FALSE, equispaced.log = FALSE)),
    strip = lattice::strip.custom(style = 1, bg = "grey85"),
    panel = function(...) {
      lattice::panel.grid(h = -1, v = -1)
      lattice::panel.xyplot(...)
    },
    ...
  )
}
