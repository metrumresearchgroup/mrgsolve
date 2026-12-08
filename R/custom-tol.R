# Copyright (C) 2013 - 2025  Metrum Research Group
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


initialize_tol <- function(x, tol = c("rtol", "atol"), .default = NULL) {
  tol <- match.arg(tol)
  sname_vec <- paste0("vec_", tol)
  values_vec <- slot(x, sname_vec)
  cmts <- Cmt(x)
  if(length(values_vec) == neq(x)) {
    check_vec_tol_slots(x, tol)
    return(x)
  }
  if(length(values_vec) > 0) {
    # Call this to generate the error
    check_vec_tol_slots(x, tol)
  }
  if(is.null(.default)) .default <- slot(x, tol)
  values <- rep(.default, length(cmts))
  names(values) <- cmts
  slot(x, sname_vec) <- values
  check_vec_tol_slots(x, tol)
  x
}

customize_tol <- function(x, val = list(), tol = c("rtol", "atol"), .default = NULL, ...) {
  tol <- match.arg(tol)
  val <- c(list(...), val)
  if(!length(val)) {
    if(is.null(.default)) {
      return(x)
    }
    val <- setNames(rep(.default, neq(x)), Cmt(x))
  }
  valid_tol_data(val, x)
  val <- val[!duplicated(names(val))]
  x <- initialize_tol(x, tol = tol, .default =.default)
  sname_vec <- paste0("vec_", tol)
  values_vec <- slot(x, sname_vec)
  current <- as.list(slot(x, sname_vec))
  updated <- update_list(current, as.list(val))
  slot(x, sname_vec) <- unlist(updated)
  check_vec_tol_slots(x, tol)
  x
}

valid_tol_data <- function(val, x) {
  named <- is_named(val)
  type_list <- is.list(val) && all(vapply(val, single.number, TRUE))
  type_numeric <- is.atomic(val) && is.numeric(val)
  type <- type_list || type_numeric
  if(!named || !type) {
    abort("tolerance data must be a named numeric list or vector.")
  }
  bad <- setdiff(names(val), Cmt(x))
  if(length(bad)) {
    msg <- "Invalid compartment names in tolerance data:"
    names(bad) <- rep("x", length(bad))
    abort(c(msg, bad))
  }
}

check_vec_tol_slots <- function(x, scope = c("both", "rtol", "atol")) {
  scope <- match.arg(scope)
  n <- neq(x)
  cmts <- Cmt(x)
  msg <- NULL
  if(scope %in% c("both", "rtol")) {
    check_rtol <- length(x@vec_rtol) == n
    check_rtol_names <- identical(names(x@vec_rtol), cmts)
    no_names <- !is_named(x@vec_rtol)
    if(!check_rtol) {
      msg <- c(msg, "custom rtol vector is not the correct size.")
    }
    if(check_rtol && !check_rtol_names) {
      if(no_names) {
        msg <- c(msg, "custom rtol vector is unnamed.")
      } else {
        msg <- c(msg, "custom rtol vector is in the wrong order.")  
      }
    }
  }
  if(scope %in% c("both", "atol")) { 
    check_atol <- length(x@vec_atol) == n
    check_atol_names <- identical(names(x@vec_atol), cmts)
    no_names <- !is_named(x@vec_atol)
    if(!check_atol) {
      msg <- c(msg, "custom atol vector is not the correct size.")
    }
    if(check_atol && !check_atol_names) {
      if(no_names) {
        msg <- c(msg, "custom atol vector is unnamed.")
      } else {
        msg <- c(msg, "custom atol vector is in the wrong order.")  
      }
    }
  }
  if(is.null(msg)) return(invisible(TRUE))
  header <- "Problems were found in custom tolerance vectors:"
  footer <- "Consider runing `reset_tol()` to start over."
  names(msg) <- "x"
  abort(message = header, body = msg, footer = footer)
}

check_itol <- function(x) {
  if(x@itol==1 || x@itol==4) return(invisible(TRUE))
  abort("`itol` must be either 1 or 4.", body = c(x = x@itol))
}

#' Customize tolerances for specific compartments
#' 
#' These functions update the relative or absolute tolerance values
#' only for the custom tolerance configuration. 
#' 
#' @param .x a model object.
#' @param .rtol a named numeric list or vector, where names reference
#' selected model compartments and relative tolerances for those 
#' compartments; `custom_tol()` also accepts the name of an object in the 
#' model environment to be used. 
#' @param .atol a named numeric list or vector, where names reference
#' selected model compartments and absolute tolerances for those 
#' compartments; `custom_tol()` also accepts the name of an object in the 
#' model environment to be used.  
#' @param .default the default tolerance value to use for compartments not 
#' listed in `.rtol`, `.atol`, or `...`; if not supplied, the current scalar 
#' value in `.x` will be used.
#' @param .use `logical`; if `TRUE`, then a call to [use_custom_tol()] will be 
#' made prior to return; if `FALSE`, a call to [use_scalar_tol()] will be made; 
#' under expected use, the value for this argument is kept `TRUE`, so that 
#' whenever tolerances are customized, they will be used in the next simulation 
#' run. 
#' @param ... `name`/`value` pairs, where `name` references a model compartment
#' and `value` is a new, numeric value to use for `rtol` or `atol`. 
#' 
#' @details
#' New tolerance values can be supplied by either a named, numeric vector or 
#' list via `.rtol` and `.atol` or via `...` or by both. If duplicate 
#' compartment names are found in `...` and either `.rtol` or `.atol`, the value 
#' passed via `...` will take precedence. 
#' 
#' The `custom_tol()` function provides a mechanism for coding customized
#' tolerances into the model file itself. Simply create named numeric lists
#' or vectors for customized `rtol` or `atol` in a `$ENV` block. On loading 
#' the model, call `custom_tol()` and supply the names of those objects as
#' `.rtol` and `.atol`. 
#' 
#' @return An updated model object.
#' 
#' @examples
#' mod <- house()
#' mod <- custom_rtol(mod, GUT = 1e-2, CENT = 1e-3)
#' 
#' new_tolerances <- c(GUT = 1e-4, RESP = 1e-5)
#' mod <- custom_rtol(mod, new_tolerances, RESP = 1e-6)
#' 
#' @seealso [reset_tol()], [use_custom_tol()], [use_scalar_tol()], [get_tol()]
#' 
#' @name custom_tol
#' @md
#' @export 
custom_tol <- function(.x, .rtol = NULL, .atol = NULL) {
  if(is.character(.rtol) && length(.rtol)==1) {
    .rtol <- get(.rtol, envir = env_get_env(.x), inherits = FALSE, mode = "numeric")
  }
  if(is.character(.atol) && length(.atol)==1) {
    .atol <- get(.atol, envir = env_get_env(.x), inherits = FALSE, mode = "numeric")
  }
  .x <- custom_rtol(.x, .rtol = .rtol, .default = .x@rtol)
  .x <- custom_atol(.x, .atol = .atol, .default = .x@atol)
  .x
}

#' @rdname custom_tol
#' @export
custom_rtol <- function(.x, .rtol = list(), .default = NULL, .use = TRUE, ...) {
  if(!is.mrgmod(.x)) mod_first() 
  .x <- customize_tol(x = .x, val = .rtol, tol = "rtol", .default = .default, ...)
  if(isTRUE(.use)) {
    .x <- use_custom_tol(.x)    
  } 
  if(isFALSE(.use)) {
    .x <- use_scalar_tol(.x)
  }
  .x
}

#' @rdname custom_tol
#' @export
custom_atol <- function(.x, .atol = list(), .default = NULL, .use = TRUE, ...) {
  if(!is.mrgmod(.x)) mod_first()
  .x <- customize_tol(x = .x, val = .atol, tol = "atol", .default = .default, ...) 
  if(isTRUE(.use)) {
    .x <- use_custom_tol(.x)    
  } 
  if(isFALSE(.use)) {
    .x <- use_scalar_tol(.x)
  }
  .x
}

#' Reset all model tolerances
#' 
#' These functions reset both scalar and customized values for both 
#' relative and absolute tolerances. All functions reset tolerances to a single, 
#' common `rtol` or `atol`.  The functions do _not_ change which tolerance 
#' configuration is used for simulation (e.g., scalar or customized); see 
#' [use_custom_tol()] and [use_scalar_tol()] to make that change in the model 
#' object.
#' 
#' @param x a model object.
#' @param rtol global relative tolerance for both scalar and customized
#' configurations; if not supplied, the current model's scalar `rtol` value is 
#' used. 
#' @param atol global absolute tolerance for both scalar and customized
#' configurations; if not supplied, the current model's scalar `atol` value is 
#' used. 
#' 
#' @return An updated model object.
#' 
#' @examples
#' mod <- house()
#' mod <- reset_tol(mod, rtol = 1e-6, atol = 1e-10)
#' mod
#' 
#' @seealso [custom_tol()], [use_custom_tol()], [use_scalar_tol()], [get_tol()]
#' 
#' @name reset_tol
#' @md
#' @export
reset_tol <- function(x, rtol = NULL, atol = NULL) {
  if(!is.mrgmod(x)) mod_first()
  if(!is.numeric(rtol)) {
    rtol <- x@rtol
  }
  if(!is.numeric(atol)) {
    atol <- x@atol
  }
  x <- reset_rtol(x, rtol = rtol)
  x <- reset_atol(x, atol = atol)
  x
}
#' @rdname reset_tol
#' @export
reset_rtol <- function(x, rtol = NULL) {
  if(!is.mrgmod(x)) mod_first()
  if(!is.numeric(rtol)) {
    rtol <- x@rtol  
  }
  x@vec_rtol <- numeric(0)
  x <- update(x, rtol = rtol)
  x <- initialize_tol(x, .default = rtol, tol = "rtol")
  x
}

#' @rdname reset_tol
#' @export
reset_atol <- function(x, atol = NULL) {
  if(!is.mrgmod(x)) mod_first()
  if(!is.numeric(atol)) {
    atol <- x@atol  
  }
  x@vec_atol <- numeric(0)
  x <- update(x, atol = atol)
  x <- initialize_tol(x, .default = atol, tol = "atol")
  x
}


#' Extract rtol and atol information from a model object
#' 
#' @param x a model object.
#' 
#' @return A data frame (`get_tol()`) or a named list (`get_tol_list()`).
#' 
#' @examples
#' mod <- house()
#' get_tol(mod)
#' get_tol_list(mod)
#' 
#' @seealso [reset_tol()], [custom_tol()], [use_custom_tol()], [use_scalar_tol()]
#' 
#' @name get_tol
#' @md
#' @export
get_tol <- function(x) {
  if(!is.mrgmod(x)) mod_first()
  rtol <- x@vec_rtol
  atol <- x@vec_atol
  if(!length(rtol)) {
    rtol <- rep(NA_real_, neq(x))  
  } else {
    check_vec_tol_slots(x, "rtol")  
  }
  if(!length(atol)) {
    atol <- rep(NA_real_, neq(x))   
  } else {
    check_vec_tol_slots(x, "atol")  
  }
  data.frame(
    cmt = Cmt(x),
    custom_rtol = rtol, 
    custom_atol = atol, 
    scalar_rtol = x@rtol, 
    scalar_atol = x@atol, 
    row.names = NULL, 
    stringsAsFactors = FALSE
  )
}

#' @rdname get_tol
#' @export
get_tol_list <- function(x) {
  if(!is.mrgmod(x)) mod_first()
  data <- get_tol(x)
  cmt <- data$cmt
  data$cmt <- NULL
  l <- as.list(data)
  l <- lapply(as.list(data), function(tol) {
    setNames(as.list(tol), cmt)  
  })
  l
}

#' Set up a model object to use either scalar or custom tolerances
#' 
#' Call `use_custom_tol()` to use custom relative and absolute tolerances in 
#' a model; call `use_scalar_tol()` to revert to the traditional configuration
#' where a single `rtol` and `atol` are applied to all compartments. 
#' 
#' @param x a model object.
#' 
#' @return An updated model object.
#' 
#' @details
#' If customized tolerances have not been initialized yet, they will be,
#' assigning the current `rtol` or `atol` for every compartment. These default
#' values can be updated using [custom_rtol()], [custom_atol()], or 
#' [custom_tol()].
#' 
#' @examples
#' mod <- house()
#' 
#' mod <- use_custom_tol(mod)
#' mod
#' 
#' mod <- use_scalar_tol(mod)
#' mod
#' 
#' @seealso [custom_tol()], [reset_tol()], [get_tol()]
#' 
#' @md
#' @export
use_custom_tol <- function(x) {
  if(!is.mrgmod(x)) mod_first()
  x <- initialize_tol(x, .default = x@rtol, tol = "rtol")
  x <- initialize_tol(x, .default = x@atol, tol = "atol")
  x@itol <- 4
  x
}

#' @rdname use_custom_tol
#' @export
use_scalar_tol <- function(x) {
  if(!is.mrgmod(x)) mod_first()
  x@itol <- 1  
  x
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
#' @param ... for a model object: arguments passed to [update()] to change
#' the model before simulating, such as `end` or `delta`, as in
#' [stiffness()]. Not used for a [stiffness()] result.
#' @param mult multipliers for the tolerances; values below 1 tighten them
#' and values above 1 loosen them. The default checks tolerances 10 times
#' tighter and 10 times looser.
#' @param vary which tolerances to change: `"rtol"`, `"atol"`, and / or
#' `"both"` (`rtol` and `atol` together). Each value is checked separately
#' with each multiplier; the default checks `rtol` only. Use
#' `c("rtol", "atol")` to see which one matters.
#'
#' @return An object of class `mrgtolcheck`, a list with
#' - `summary`: a tibble with one row per run, ordered by `mult`,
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
#' - `outputs`: a tibble with one row per output per alternate run:
#'   `vary`, `mult`, `tolerance`, `logTol`, the output name, the largest absolute
#'   difference from the run with the model's tolerances (`max_diff`), the
#'   output's scale (largest absolute value), the difference relative to
#'   that scale (`rel_diff`), and the `time` where the largest difference
#'   happened
#'
#' `as.data.frame()` returns `summary` as a plain data frame.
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
#' is reported in `summary`, along with the total solver steps when solver
#' statistics are available.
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
#' # Or start from the model, without assessing stiffness
#' tol_check(mod, events = ev(amt = 100, ii = 24, addl = 6), end = 168)
#' }
#'
#' @seealso [stiffness()]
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
tol_check.mrgmod <- function(x, events = NULL, ..., mult = c(0.1, 10),
                             vary = "rtol") {
  x <- update(x, ...)
  setup <- stiffness_sim(x, events, "tol_check()")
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
  runs <- as_tibble(runs[order(runs$mult), , drop = FALSE])
  structure(
    list(
      summary = runs, 
      outputs = if(!is.null(checked$table)) as_tibble(checked$table)
    ),
    class = "mrgtolcheck"
  )
}

#' @export
print.mrgtolcheck <- function(x, ...) {
  print(x$summary, ...)
  invisible(x)
}

#' @method as.data.frame mrgtolcheck
#' @export
as.data.frame.mrgtolcheck <- function(x, row.names = NULL, optional = FALSE,
                                      ...) {
  as.data.frame(x$summary)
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
