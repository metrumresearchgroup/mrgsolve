#' Simulate a batch of independent data sets
#'
#' A plan keeps local R worker processes alive across batches. Each element
#' of the batch is passed as `data` to [mrgsim()] in a worker, with the
#' model and simulation arguments from the plan.
#'
#' @param x A compiled mrgsolve model object. The shared object must remain
#'   accessible to the workers for the lifetime of the plan.
#' @param ... Fixed arguments passed to [mrgsim()] for every simulation.
#' @param workers Positive integer number of R worker processes.
#' @param data A list of data frames, matrices, or event objects. Supply
#'   `data` when creating the plan to stage it for repeated batches.
#'   Supplying `data` to `mrgsim_batch()` runs a one-off batch.
#' @param summary Optional function called on each simulation result in the
#'   worker. Its return value is sent back in place of the simulation result.
#'   Use qualified package names and capture any needed local variables.
#' @param plan A plan returned by `mrgsim_plan()`.
#' @param seed Optional integer seed. The random stream for each list
#'   position is independent of worker count and scheduling.
#' @return `mrgsim_plan()` returns a plan. `mrgsim_batch()` returns a list
#'   of results in input order with the input names.
#' @details
#' This experimental interface requires the optional mizu package. Use
#' `close(plan)` to stop the workers when finished. The workers retain
#' loaded model code between jobs. Model code must initialize mutable state
#' as needed for each simulation. Errors in individual jobs fail the batch.
#' @md
#' @export
mrgsim_plan <- function(x, ..., workers = 2L, data = NULL, summary = NULL) {
  if(!is.mrgmod(x)) mod_first()
  if(!is.numeric(workers) || length(workers) != 1L ||
     !is.finite(workers) || workers < 1 || workers > .Machine$integer.max ||
     workers != floor(workers)) {
    stop("`workers` must be a positive integer.", call. = FALSE)
  }
  if(!is.null(summary) && !is.function(summary)) {
    stop("`summary` must be a function or NULL.", call. = FALSE)
  }
  if(!is.null(data)) validate_batch_data(data)
  if(!requireNamespace("mizu", quietly = TRUE) ||
     utils::packageVersion("mizu") < "0.1.1") {
    stop('Install mizu (>= 0.1.1) to create a simulation plan.', call. = FALSE)
  }
  if(!inherits(x, "packmod")) {
    x@soloc <- dirname(normalizePath(sodll(x), mustWork = TRUE))
  }
  args <- list(...)
  plan <- new.env(parent = emptyenv())
  plan$pool <- mizu::mizu_pool(n_workers = as.integer(workers))
  ready <- FALSE
  on.exit(if(!ready) mizu::mizu_pool_stop(plan$pool))
  plan$model <- x
  plan$args <- args
  plan$summary <- summary
  if(!is.null(data)) {
    plan$prepared <- mizu::mizu_map_prepare(
      plan$pool, data, simulate_batch_item, model = x, args = args,
      summarize = summary
    )
    plan$data_names <- names(data)
  }
  class(plan) <- "mrgsim_plan"
  ready <- TRUE
  plan
}

#' @rdname mrgsim_plan
#' @export
mrgsim_batch <- function(plan, data = NULL, seed = NULL) {
  if(!inherits(plan, "mrgsim_plan") || is.null(plan$pool)) {
    stop("`plan` must be an open simulation plan.", call. = FALSE)
  }
  if(is.null(data)) {
    if(is.null(plan$prepared)) {
      stop("Supply a list of data sets to simulate.", call. = FALSE)
    }
    result_names <- plan$data_names
    task <- mizu::mizu_map_run(plan$prepared, .seed = seed)
  } else {
    validate_batch_data(data)
    result_names <- names(data)
    task <- mizu::mizu_map(
      plan$pool, data, simulate_batch_item, model = plan$model,
      args = plan$args, summarize = plan$summary, .seed = seed
    )
  }
  on.exit(mizu::mizu_cancel(task))
  out <- mizu::mizu_collect(task)
  names(out) <- result_names
  out
}

#' @export
close.mrgsim_plan <- function(con, ...) {
  if(!is.null(con$pool)) {
    mizu::mizu_pool_stop(con$pool)
    con$prepared <- NULL
    con$pool <- NULL
  }
  invisible(NULL)
}

validate_batch_data <- function(data) {
  if(!is.list(data) || is.data.frame(data) ||
     !all(vapply(data, function(x) is.data.frame(x) || is.matrix(x) ||
                   is.ev(x), logical(1)))) {
    stop("`data` must be a list of data frames, matrices, or event objects.",
         call. = FALSE)
  }
}

simulate_batch_item <- function(data, model, args, summarize) {
  if(inherits(model, "packmod")) loadNamespace(model@package)
  out <- do.call(mrgsim, c(list(x = model, data = data), args))
  if(is.null(summarize)) return(out)
  if(!"package:mrgsolve" %in% search()) {
    suppressPackageStartupMessages(library("mrgsolve"))
  }
  summarize(out)
}
