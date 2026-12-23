# $LINCMT: NONMEM-style rate constants to ODEs for linear compartment 
# models.
#
# Rate constants are plain symbols: K12 is compartment 1 to 2, K10 is
# compartment 1 to output. When there are 10 or more compartments the names
# must be separated with an underscore (K1_12, K12_2, K10_0) because K122 and
# K112 can't be parsed uniquely. The default solver is the
# matrix exponential (the equations are linear); we generate the dxdt equations 
# from the K symbols and the code in the block follows them.

# $LINCMT replaces $ODE (and $DES), so it can't be combined with them or 
# with the other ways of specifying the dynamics.
#
# blocks: block names after aliases and partial matches are expanded
# incoming: the names as the user wrote them
check_lincmt_blocks <- function(blocks, incoming) {
  conflict <- c("ODE", "PKMODEL", "PRED")
  found <- blocks %in% conflict
  if(any(found)) {
    what <- paste0("$", incoming[found][1])
    abort(
      c(
        paste0("$LINCMT can't be used with ", what, "."),
        i = "Put additional derivative code in the $LINCMT block."
      ),
      call = NULL
    )
  }
  invisible(NULL)
}

# Interpret the K symbols in a set of tokens.
#
# tokens: candidate symbols (variables in the model code plus parameter names)
# n: number of compartments
#
# Returns a data frame with one row per name that looks like a rate constant:
# `symbol`, `from`, `to` (-1 if the name can't be read) and `message`, which is
# empty for a valid symbol and otherwise says what is wrong with it.
lincmt_parse <- function(tokens, n) {
  tokens <- unique(tokens[!is.na(tokens)])
  # K<i>_<j> is always allowed; K<i><j> is the unseparated form (K1 is just
  # an ordinary name)
  sep <- grepl("^K[0-9]+_[0-9]+$", tokens)
  nosep <- grepl("^K[0-9]{2,}$", tokens)
  symbol <- tokens[sep | nosep]
  sep <- grepl("_", symbol, fixed = TRUE)
  digits <- sub("^K", "", symbol)

  # The two compartment numbers as text; unseparated names must be 2 digits
  two <- !sep & nchar(digits) == 2
  a <- ifelse(sep, sub("_.*$", "", digits), ifelse(two, substr(digits, 1, 1), "-1"))
  b <- ifelse(sep, sub("^.*_", "", digits), ifelse(two, substr(digits, 2, 2), "-1"))
  from <- as.numeric(a)
  to <- as.numeric(b)
  flow <- paste(from, to)

  # Each rule is a logical vector and the message for symbols that fail it. 
  # The first rule a symbol fails gives its message.
  rules <- list(
    list(
      !sep & n >= 10,
      paste0(
        "ambiguous with ", n, " compartments; use K<from>_<to> (e.g., K1_12 ",
        "or K12_2; K10_0 for elimination from compartment 10)"
      )
    ),
    list(
      !sep & !two,
      "can't interpret; use K<from>_<to> for multi-digit compartment numbers"
    ),
    list(
      grepl("^0[0-9]", a) | grepl("^0[0-9]", b),
      "leading zeros are not allowed"
    ),
    list(
      from < 1 | from > n | to < 0 | to > n | from == to,
      paste0(
        "not valid with ", n, " compartment(s); need 1 <= from <= ", n, 
        ", 0 <= to <= ", n, ", and from != to"
      )
    ),
    list(
      duplicated(flow),
      "defines the same flow as another rate constant"
    )
  )
  message <- character(length(symbol))
  for(rule in rules) {
    hit <- rule[[1]] %in% TRUE & !nzchar(message)
    message[hit] <- rule[[2]]
  }
  # Name the symbol that came first
  dup <- grepl("^defines the same flow", message)
  message[dup] <- paste("defines the same flow as", symbol[match(flow, flow)][dup])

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

# Generate the derivative code from the rate constants. Symbols are used as is, so a
# rate constant defined with #define must have its own parentheses if the
# expression has an operator in it (e.g., #define K12 (CL/V)).
#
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

# Called from mread() after the model object is made. 
#
# Candidate symbols are the parameter names and the variables that mread found
# in the model code (`build$cpp_variables`; declarations with a type, 
# #define and autodec). The generated equations go in front of the user's 
# $LINCMT code, so rate constants set in $LINCMT, $TABLE or $EVENT would be stale
# and are an error.
lincmt_spec <- function(x, build) {
  cmt <- Cmt(x)
  if(!length(cmt)) {
    stop(
      "$LINCMT requires compartments; use $CMT or $INIT.", call. = FALSE
    )
  }
  
  cppv <- build[["cpp_variables"]]
  vars <- cppv[["var"]]
  context <- cppv[["context"]]

  k <- lincmt_symbols(c(Pars(x), vars), length(cmt))

  # Variables in these contexts (see move_global2()) are assigned before $LINCMT
  # runs; a rate constant defined anywhere else would be stale
  ok <- vars[context %in% c("global", "preamble", "main", "auto")]
  symbol <- k[["symbol"]]
  late <- symbol[symbol %in% vars & !(symbol %in% ok)]
  if(length(late)) {
    abort(
      c(
        "Rate constant(s) must be defined in $MAIN, $GLOBAL or $PARAM, not in later blocks:",
        setNames(late, "*")
      ),
      call = NULL
    )
  }
  
  lincmt_equations(cmt, k)
}
