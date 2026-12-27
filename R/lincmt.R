# $LINCMT: NONMEM-style rate constants to ODEs for linear compartment 
# models (ADVAN5).
#
# Rate constants are plain symbols: K12 is compartment 1 to 2, K10 is
# compartment 1 to output. Output is also compartment n+1, so K13 is the same
# flow as K10 in a 2 compartment model. The letter T separates the two 
# compartment numbers (K1T12, K12T1, K10T0) and is needed only when the name
# can be read more than one way (K111 with 11 compartments is K1T11 or K11T1).
# The default solver is the matrix exponential (the equations are linear); we 
# generate the dxdt equations from the K symbols; the block takes no code.

# $LINCMT replaces $ODE (and $DES), so it can't be combined with them or 
# with the other ways of specifying the dynamics.
#
# blocks: block names after aliases and partial matches are expanded
# incoming: the names as the user wrote them
check_lincmt_blocks <- function(blocks, incoming) {
  conflict <- c("ODE", "PKMODEL", "PRED", "VCMT", "TRANSIT")
  found <- blocks %in% conflict
  if(any(found)) {
    what <- paste0("$", incoming[found][1])
    abort(
      c(
        paste0("$LINCMT can't be used with ", what, ".")
      ),
      call = NULL
    )
  }
  invisible(NULL)
}

# $LINCMT takes no code: the equations are generated from the rate constants,
# which are defined in $MAIN or $PARAM. Comments are allowed.
#
# code: the lines of the block
lincmt_check_empty <- function(code) {
  text <- paste(code, collapse = "\n")
  text <- gsub("(?s)/\\*.*?\\*/", "", text, perl = TRUE)
  text <- gsub("//[^\n]*", "", text)
  if(nzchar(trimws(text))) {
    abort(
      c(
        "$LINCMT does not accept code.",
        i = paste0("Found: ", trimws(strsplit(trimws(text), "\n")[[1]][1])),
        i = "Define the rate constants (e.g. K12, K10) in $MAIN or $PARAM."
      ),
      call = NULL
    )
  }
  invisible(NULL)
}

# Can `a` (from) and `b` (to) be compartment numbers? Both are text; the
# output is 0 or n+1.
lincmt_valid_pair <- function(a, b, n) {
  if(grepl("^0[0-9]", a) || grepl("^0[0-9]", b)) return(FALSE)
  from <- as.numeric(a)
  to <- as.numeric(b)
  from >= 1 && from <= n && to >= 0 && to <= n + 1 && from != to
}

# Interpret the K symbols in a set of tokens.
#
# tokens: candidate symbols (variables in the model code plus parameter names)
# n: number of compartments, not counting the output
#
# Returns a data frame with one row per name that looks like a rate constant:
# `symbol`, `from`, `to` (0 is the output; -1 if the name can't be read) and 
# `message`, which is empty for a valid symbol and otherwise says what is wrong
# with it.
lincmt_parse <- function(tokens, n) {
  tokens <- unique(tokens[!is.na(tokens)])
  # K<i>T<j> is always allowed; K<i><j> is the unseparated form (K1 is just
  # an ordinary name)
  symbol <- tokens[grepl("^K[0-9]+T[0-9]+$", tokens) | grepl("^K[0-9]{2,}$", tokens)]
  from <- to <- rep(-1, length(symbol))
  message <- character(length(symbol))

  for(i in seq_along(symbol)) {
    digits <- sub("^K", "", symbol[i])
    if(grepl("T", digits, fixed = TRUE)) {
      cand <- list(strsplit(digits, "T", fixed = TRUE)[[1]])
    } else {
      cut <- seq_len(nchar(digits) - 1)
      cand <- lapply(cut, function(j) {
        c(substr(digits, 1, j), substr(digits, j + 1, nchar(digits)))
      })
    }
    ok <- vapply(cand, function(x) lincmt_valid_pair(x[1], x[2], n), TRUE)
    if(sum(ok) == 1) {
      cand <- cand[[which(ok)]]
      from[i] <- as.numeric(cand[1])
      to[i] <- as.numeric(cand[2])
      # the output is compartment n+1
      if(to[i] == n + 1) to[i] <- 0
    } else if(sum(ok) > 1) {
      reads <- vapply(cand[ok], function(x) paste0("K", x[1], "T", x[2]), "")
      message[i] <- paste0(
        "ambiguous with ", n, " compartments (could be ", 
        paste(reads, collapse = " or "), "); use K<from>T<to>"
      )
    } else {
      message[i] <- paste0(
        "can't interpret with ", n, " compartment(s); need 1 <= from <= ", n, 
        ", 0 <= to <= ", n + 1, " (", n + 1, " is the output, same as 0), ",
        "from != to and no leading zeros; use K<from>T<to> for multi-digit ",
        "compartment numbers"
      )
    }
  }

  # Name the symbol that came first
  good <- which(!nzchar(message))
  flow <- paste(from[good], to[good])
  dup <- duplicated(flow)
  message[good[dup]] <- paste(
    "defines the same flow as", symbol[good[match(flow, flow)[dup]]]
  )

  data.frame(
    symbol = symbol, 
    from = from, 
    to = to, 
    message = message,
    stringsAsFactors = FALSE
  )
}

# Find the K symbols in a set of tokens; stop if any of them has a problem.
#
# Returns a data frame with columns `symbol`, `from`, `to` (to = 0 is output).
lincmt_symbols <- function(tokens, n) {
  ans <- lincmt_parse(tokens, n)
  bad <- nzchar(ans[["message"]])
  if(any(bad)) {
    abort(
      c(
        "Problem with rate constant name(s) for $LINCMT:",
        setNames(paste0(ans$symbol[bad], ": ", ans$message[bad]), "*")
      ),
      call = NULL
    )
  }
  if(!nrow(ans)) {
    stop(
      "No rate constants (e.g., K12, K21, K10) were found for $LINCMT.", call. = FALSE
    )
  }
  ans <- ans[, c("symbol", "from", "to"), drop = FALSE]
  ans[order(ans$from, ans$to), , drop = FALSE]
}

# Generate balances, grouping macro expressions before multiplication.
# cmt: compartment names
# k: data frame from lincmt_symbols()
lincmt_equations <- function(cmt, k) {
  vapply(seq_along(cmt), FUN.VALUE = "", function(i) {
    inflow <- k[k$to == i, , drop = FALSE]
    outflow <- k[k$from == i, , drop = FALSE]
    terms <- character(0)
    if(nrow(inflow)) {
      terms <- paste0(inflow$symbol, "*", cmt[inflow$from])
      terms <- paste(terms, collapse = " + ")
    }
    if(nrow(outflow)) {
      out <- paste(outflow$symbol, collapse = " + ")
      if(nrow(outflow) > 1) out <- paste0("(", out, ")")
      out <- paste0(out, "*", cmt[i])
      terms <- if(length(terms)) paste(terms, "-", out) else paste0("-", out)
    }
    if(!length(terms)) terms <- "0"
    paste0("dxdt_", cmt[i], " = ", terms, ";")
  })
}

# Called from mread() after the model object is made. Returns a list with the
# generated `equations` for $ODE, the `rates` table (from, to; row i is pred slot
# i - 1) and the `pred` lines for the end of $MAIN.
#
# Candidate symbols are parameter names (including $FIXED) and the variables that mread found
# in the model code (`build$cpp_variables`; declarations with a type, 
# #define and autodec). The generated equations go in front of the user's 
# $LINCMT code, so rate constants set in $LINCMT, $TABLE or $EVENT would be stale
# and are an error.
lincmt_spec <- function(x, build, spec) {
  cmt <- Cmt(x)
  if(!length(cmt)) {
    stop(
      "$LINCMT requires compartments; use $CMT or $INIT.", call. = FALSE
    )
  }
  
  cppv <- build[["cpp_variables"]]
  vars <- cppv[["var"]]
  context <- cppv[["context"]]

  k <- lincmt_symbols(unique(c(Pars(x), names(x@fixed), vars)), length(cmt))

  # autodec pools assignments across blocks. Check the original blocks
  # before accepting an automatically declared rate.
  ok <- vars[context %in% c("global", "preamble", "main")]
  if(any(context == "auto")) {
    early <- autodec_vars(spec, c("PREAMBLE", "MAIN"))
    ok <- c(ok, intersect(vars[context == "auto"], early))
  }
  symbol <- k[["symbol"]]
  assigned_late <- autodec_vars(spec, c("ODE", "TABLE", "EVENT"))
  late <- intersect(symbol, union(setdiff(vars, ok), assigned_late))
  if(length(late)) {
    abort(
      c(
        "Rate constant(s) must be defined before $LINCMT (e.g. in $MAIN or $PARAM):",
        setNames(late, "*")
      ),
      call = NULL
    )
  }
  
  # A rate defined by a macro is expanded wherever it is used, so the derivative
  # code would re-evaluate it at every call while pred holds the $MAIN value.
  # Copy it to a variable at the end of $MAIN; the equations and pred both read
  # that copy.
  macro <- symbol %in% build[["defines"]]
  hidden <- paste0("lincmt_", symbol[macro])
  k$symbol[macro] <- hidden
  rates <- data.frame(from = k$from, to = k$to, name = symbol,
                      stringsAsFactors = FALSE)
  eq <- lincmt_equations(cmt, k)
  pred <- k$symbol
  list(equations = eq, rates = rates, guard = lincmt_guard(length(pred)),
       globals = if(length(hidden)) sprintf("double %s = 0;", hidden) else character(0),
       pred = c(sprintf("%s = (%s);", hidden, symbol[macro]), lincmt_pred(pred)))
}

# First statement of $MAIN: size pred to hold one slot per rate constant (in
# rate table order) plus the trailing "fresh" flag.
lincmt_guard <- function(n) {
  sprintf("if (_pred_.size() < %d) _pred_.resize(%d);", n + 1L, n + 1L)
}

# Code for the end of $MAIN that copies each rate constant into the pred array (the same array $PKMODEL uses), then sets the flag
# slot after the last of them. The slot is the row of the rate table stored on
# the model (from, to) and the pred array line up. An early return in user code
# skips these lines and leaves the flag at zero; the EXPM advance zeroes the
# flag and stops if it finds it zero.
lincmt_pred <- function(values) {
  if(!length(values)) return(character(0))
  c(sprintf("_pred_[%d] = %s;", seq_along(values) - 1L, values),
    sprintf("_pred_[%d] = 1;", length(values)))
}

check_expm <- function(x) {
  info <- shlib(x)[["lincmt"]]
  if(is.null(info)) {
    stop('The matrix exponential solver requires a linear model with a $LINCMT block.', call. = FALSE)
  }
}
