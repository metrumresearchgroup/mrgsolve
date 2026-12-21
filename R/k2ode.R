# $PLUGIN k2ode: NONMEM-style rate constants to ODEs for linear compartment 
# models.
#
# Rate constants are plain symbols: K12 is compartment 1 to 2, K10 is
# compartment 1 to output. When there are 10 or more compartments the names
# must be separated with an underscore (K1_12, K12_2, K10_0) because K122 and
# K112 can't be parsed uniquely. The model is solved with the ODE solvers;
# we generate the dxdt equations from the K symbols.

# Find the K symbols in a set of tokens.
#
# tokens: all candidate symbols (tokens in $MAIN plus parameter names)
# n: number of compartments
#
# Returns a data frame with columns `symbol`, `from`, `to` (to = 0 is output).
k2ode_symbols <- function(tokens, n) {
  tokens <- unique(tokens)

  # Always allowed: K<i>_<j>
  sep <- grepl("^K[0-9]+_[0-9]+$", tokens)
  # n <= 9: K<i><j> with one digit each
  # n >= 10: any other K<digits> is ambiguous
  nosep <- grepl("^K[0-9]{2,}$", tokens)

  if(n >= 10 && any(nosep)) {
    stop(
      "Ambiguous rate constant name(s) in a model with ", n, " compartments: ",
      paste(tokens[nosep], collapse = ", "),
      "\n  Use K<from>_<to> (e.g., K1_12 or K12_2; K10_0 for elimination ",
      "from compartment 10).",
      call. = FALSE
    )
  }

  sym <- tokens[sep | (nosep & n <= 9)]
  if(!length(sym)) {
    stop(
      "No rate constants (e.g., K12, K21, K10) were found for the k2ode ",
      "plugin.", call. = FALSE
    )
  }

  from <- integer(length(sym))
  to <- integer(length(sym))
  for(i in seq_along(sym)) {
    s <- sym[i]
    if(grepl("_", s, fixed = TRUE)) {
      ij <- strsplit(sub("^K", "", s), "_", fixed = TRUE)[[1]]
    } else {
      digits <- strsplit(sub("^K", "", s), "")[[1]]
      if(length(digits) != 2) {
        stop(
          "Can't interpret rate constant ", s,
          "; use K<from>_<to> for multi-digit compartment numbers.",
          call. = FALSE
        )
      }
      ij <- digits
    }
    from[i] <- as.integer(ij[1])
    to[i] <- as.integer(ij[2])
    # Leading zeros (K1_01) would give two names for the same flow
    if(!identical(paste0("K", ij[1], if(grepl("_", s, fixed = TRUE)) "_" else "",
                         ij[2]), s)) {
      stop("Invalid rate constant name: ", s, call. = FALSE)
    }
  }

  bad <- from < 1 | from > n | to < 0 | to > n | from == to
  if(any(bad)) {
    stop(
      "Rate constant(s) not valid for a model with ", n, " compartment(s): ",
      paste(sym[bad], collapse = ", "),
      "\n  K<from><to> needs 1 <= from <= ", n, ", 0 <= to <= ", n,
      ", and from != to.",
      call. = FALSE
    )
  }

  ans <- data.frame(symbol = sym, from = from, to = to, stringsAsFactors = FALSE)
  ans[order(ans$from, ans$to), , drop = FALSE]
}

# Generate the $ODE code from the rate constants.
#
# cmt: compartment names
# k: data frame from k2ode_symbols()
k2ode_equations <- function(cmt, k) {
  vapply(seq_along(cmt), FUN.VALUE = "", function(i) {
    inflow <- k[k$to == i, , drop = FALSE]
    outflow <- k[k$from == i, , drop = FALSE]
    terms <- character(0)
    if(nrow(inflow)) {
      terms <- paste0(inflow$symbol, "*", cmt[inflow$from])
      terms <- paste(terms, collapse = " + ")
    }
    if(nrow(outflow)) {
      out <- paste0("(", paste(outflow$symbol, collapse = " + "), ")*", cmt[i])
      terms <- if(length(terms)) paste(terms, "-", out) else paste0("-", out)
    }
    if(length(terms) == 0) terms <- "0"
    paste0("dxdt_", cmt[i], " = ", terms, ";")
  })
}

# Called from mread() after the model object is made. 
#
# Candidate symbols are the parameter names and the variables that mread found
# in the model code (`build$cpp_variables`; declarations with a type, 
# #define and autodec). The generated equations go in front of the user's 
# $ODE code, so rate constants set in $ODE, $TABLE or $EVENT would be stale
# and are an error.
k2ode_spec <- function(x, build) {
  cmt <- Cmt(x)
  if(length(cmt) == 0) {
    stop(
      "$PLUGIN k2ode requires compartments; use $CMT or $INIT.", call. = FALSE
    )
  }
  # Contexts of variables (see move_global2()) that are assigned before $ODE runs
  FINDK_CONTEXT_OK <- c("global", "preamble", "main", "auto")
  vars <- build[["cpp_variables"]]
  ok <- vars[["var"]][vars[["context"]] %in% FINDK_CONTEXT_OK]
  late <- setdiff(vars[["var"]], ok)
  late <- late[grepl("^K[0-9]+(_[0-9]+)?$", late)]
  if(length(late)) {
    stop(
      "Rate constant(s) must be defined in $MAIN, $GLOBAL or $PARAM, not in ", 
      "later blocks: ", paste(late, collapse = ", "), call. = FALSE
    )
  }
  k <- k2ode_symbols(c(Pars(x), ok), length(cmt))
  k2ode_equations(cmt, k)
}
