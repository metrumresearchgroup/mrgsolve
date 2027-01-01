# Copyright (C) 2013 - 2026 Metrum Research Group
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

## S3 methods for processing code blocks
## All of these need to be exported


# UTILS ------------------------------------------------------------------------
get_length <- function(what) sum(sapply(what,length))
handle_warn_int_div <- function(x, env, pos) {
  if(env$warn_int_div) {
    warn_int_div(x, env$incoming_names[pos])
  }
  invisible(x)
}

# GENERIC ----------------------------------------------------------------------
handle_spec_block <- function(x,...) UseMethod("handle_spec_block")

# DEFAULT ------
#' @export
handle_spec_block.default <- function(x, ...) {
  return(dump_opts(x))
}

#' Functions to parse code blocks
#' 
#' Most of the basic blocks are listed in this help topic.  
#' But see also [PKMODEL()] and [LINCMT] which have more-involved 
#' options and are documented separately.
#' 
#' @param x data
#' @param env parse environment
#' @param pos block position
#' @param annotated logical
#' @param object the name of an object in `ENV`
#' @param as_object indicates that object code is being provided
#' @param covariates logical; mark as covariates and potentially required 
#' data input
#' @param input logical; mark as potentially required data input
#' @param tag space or comma-separated user-defined tags for the parameter block
#' @param name block name
#' @param labels aliases to use for simulated ETA values
#' @param prefix a prefix to add to the label
#' @param type internal use
#' @param oclass internal use
#' @param unlinked internal use
#' @param fill deprecated; not used
#' @param number number of compartments to create
#' @param ... passed
#' 
#' @details
#' 
#' When using `object` or `as_object` populate the block contents, the following
#' types are required
#' 
#' - `PARAM`: a named list
#' - `INIT` : a named list
#' - `THETA` : a numeric vector; names are ignored
#' - `CMT`: a character vector
#' - `OMEGA`: matrix; set rownames on the matrix to create ETA labels; setting 
#'   rownames is the only way to specify `labels` when working through the 
#'   `object` or `as_object` directives
#' - `SIGMA`: matrix; set rownames on the matrix to create EPS labels; setting 
#'   rownames is the only way to specify `labels` when working through the 
#'   `object` or `as_object` directives
#' 
#' @name BLOCK_PARSE
#' @rdname BLOCK_PARSE
#' 
#' @md
#' @seealso [PKMODEL()]
NULL

# PARAM ----------------------------------------------------------------

#' @export
handle_spec_block.specPARAM <- function(x, ...) {
  scrape_and_call(x, pass = "PARAM", ...)
}

#' @rdname BLOCK_PARSE
PARAM <- function(x, 
                  env, 
                  pos = 1, 
                  annotated = FALSE,
                  object = NULL, 
                  as_object = FALSE,
                  covariates = FALSE,
                  input = FALSE,
                  tag = NULL, ...) {
  
  if(is.character(object)) {
    if(isTRUE(as_object)) {
      wstop("cannot have both @object and @as_object in a block")  
    }
    x <- object
    as_object <- TRUE
    envir <- env$ENV
  } else {
    check_block_data(x, env, pos)
    envir <- list()
  }
  
  if(as_object) {
    x <- evaluate_at_code(
      x, c("list", "parameter_list"), 
      "PARAM", 
      pos, 
      envir, 
      named = TRUE
    )
    env[["param"]][[pos]] <- x
    save_param_tag(env, names(x), covariates, input, tag)
    return(NULL)
  }
  
  if(annotated) {
    context <- env[["incoming_names"]][pos]
    context <- as.character(glue("parse annotated parameter block ({context})"))
    l <- parse_annot(x, block = "PARAM", envir = env$ENV, context = context)
    env[["param"]][[pos]] <- x <- l[["v"]]
    env[["annot"]][[pos]] <- l[["an"]]
  } else {
    x <- tolist(x,envir=env$ENV) 
    if(length(x) > 0 & !is_named(x)) {
      msg <- " invalid model specification
       Block no: {pos}
       Block type: {env$incoming_names[pos]}
       Some parameters are missing names.
      "
      stop(glue(msg), call. = FALSE)
    }
    env[["param"]][[pos]] <- x
  }
  
  save_param_tag(env, names(x), covariates, input, tag)
  
  return(NULL)
}

save_param_tag <- function(env, pars, covariates, input, tag) {
  if(isTRUE(covariates)) {
    env[["covariates"]] <- c(env[["covariates"]], pars)
    tagdf <- data.frame(
      name = pars, 
      tag = "covariates", 
      stringsAsFactors = FALSE
    )
    tagdf <- rbind(env[["param_tag"]], tagdf)
    env[["param_tag"]] <- unique(tagdf)
  }
  if(isTRUE(input)) {
    tag <- c("input", tag)  
  }
  if(is.character(tag) && length(tag) > 0) {
    tag <- cvec_cs(tag)
    tagdf <- expand.grid(name = pars, tag = tag, stringsAsFactors = FALSE)
    tagdf <- rbind(env[["param_tag"]], tagdf)
    env[["param_tag"]] <- unique(tagdf)
  }
}

# INPUT ----------------------------------------------------------------

#' @export
handle_spec_block.specINPUT <- function(x, env, ...) {
  o <- scrape_opts(x, envir = env$ENV, ...)
  o$pos <- o$env <- o$class <- o$input <- NULL
  o <- c(o, attributes(x), list(env = env, input = TRUE))
  do.call(PARAM, o) 
}

# FIXED ----------------------------------------------------------------

#' @export
handle_spec_block.specFIXED <- function(x, ...) {
  scrape_and_call(x, pass = "FIXED", ...)
}

#' @rdname BLOCK_PARSE
FIXED <- function(x, env, pos = 1, annotated = FALSE, ...) {
  
  check_block_data(x, env, pos)
  
  if(annotated) {
    context <- env[["incoming_names"]][pos]
    context <- glue("parse annotated fixed block ({context})")
    l <- parse_annot(x, block= "FIXED", envir = env$ENV, context = context)
    env[["fixed"]][[pos]] <- l[["v"]]
    env[["annot"]][[pos]] <- l[["an"]]
  } else {
    x <- tolist(x,envir=env$ENV) 
    env[["fixed"]][[pos]] <- x
  }
  
  return(NULL)
}

# THETA ------------------------------------------------------------------------

#' @export
handle_spec_block.specTHETA <- function(x, ...) {
  scrape_and_call(x, pass = "THETA", narrow = FALSE, ...)
}

#' @rdname BLOCK_PARSE
THETA <- function(x, 
                  env, 
                  pos = 1, 
                  annotated = FALSE, 
                  object = NULL, 
                  as_object = FALSE, 
                  name = "THETA", 
                  fill = NULL, ...) {
  
  if(!is.null(fill)) {
    x <- fill
    as_object <- TRUE
  }
  
  if(is.character(object)) {
    if(isTRUE(as_object)) {
      wstop("cannot have both @object and @as_object in a block")  
    }
    x <- object  
    as_object <- TRUE
    envir <- env$ENV
  } else {
    check_block_data(x, env, pos)
    envir <- list()
  }
  
  if(isTRUE(as_object)) {
    x <- evaluate_at_code(x, c("numeric", "integer"), "THETA", pos, envir)
  }
  
  if(annotated) {
    l <- parse_annot(x, noname = TRUE, block = "THETA", envir = env$ENV)
    x <- as.numeric(l[["v"]])
  } else {
    x <- tolist(paste0(cvec_cs(x),collapse=','), envir = env$ENV)
  }
  
  x <- x[!is.na(x)]
  
  if(length(x)==0) name <- character(0)
  
  names(x) <- paste0(name, seq_along(x))
  
  env[["param"]][[pos]] <- x
  
  return(NULL)
}

# INIT /CMT --------------------------------------------------------------------

#' @export
handle_spec_block.specINIT <- function(x, ...) {
  scrape_and_call(x, pass="INIT", ...)
}

#' @rdname BLOCK_PARSE
INIT <- function(x, 
                 env, 
                 pos = 1, 
                 annotated = FALSE, 
                 object = NULL, 
                 as_object = FALSE, ...) {
  
  if(is.character(object)) {
    if(isTRUE(as_object)) {
      wstop("cannot have both @object and @as_object in a block")  
    }
    x <- object
    as_object <- TRUE
    envir <- env$ENV
  } else {
    check_block_data(x, env, pos)  
    envir <- list()
  }
  
  if(as_object) {
    x <- evaluate_at_code(x, "list", "INIT", pos, envir, named = TRUE)
    env[["init"]][[pos]] <- x
    return(NULL)
  }
  
  if(annotated) {
    context <- env[["incoming_names"]][pos]
    context <- glue("parse annotated init block ({context})")
    l <- parse_annot(x, block = "INIT", envir = env$ENV, context = context)
    env[["init"]][[pos]] <- l[["v"]]
    env[["annot"]][[pos]] <- l[["an"]]
  } else {
    x <- tolist(x,envir=env$ENV) 
    if(length(x) > 0 & !is_named(x)) {
      msg <- " invalid model specification
       Block no: {pos}
       Block type: {env$incoming_names[pos]}
       Some initials are missing names
      "
      stop(glue(msg), call. = FALSE)
    }
    env[["init"]][[pos]] <- x
  }
  return(NULL)
}

#' @export
handle_spec_block.specCMT <- function(x, ...) {
  scrape_and_call(x, pass = "CMT", narrow = FALSE, ...)
}

#' @rdname BLOCK_PARSE
CMT <- function(x, 
                env, 
                pos = 1, 
                annotated = FALSE, 
                object = NULL, 
                as_object = FALSE,
                number = NULL, 
                prefix = "A", ...) {
  
  if(is.numeric(number)) {
    if(!is.character(prefix)) {
      stop("compartment prefix nust be character", call. = FALSE)  
    }
    init <- as.list(vector(mode = "numeric", length = number))
    names(init) <- paste0(prefix, seq(number))
    env[["init"]][[pos]] <- init
    return(NULL)
  }
  
  if(is.character(object)) {
    if(isTRUE(as_object)) {
      wstop("cannot have both @object and @as_object in a block")  
    }
    x <- object 
    as_object <- TRUE
    envir <- env$ENV
  } else {
    check_block_data(x, env, pos)
    envir <- list()
  }
  
  if(as_object) {
    x <- evaluate_at_code(x, "character", "CMT", pos, envir)
    x <- setNames(rep(0, length(x)), x)
    env[["init"]][[pos]] <- x
    return(NULL)
  }
  if(annotated) {
    context <- env[["incoming_names"]][pos]
    context <- glue("parse annotated compartment block ({context})")
    l <- parse_annot(
      x, novalue = TRUE, block = "CMT", envir = env$ENV, 
      context = context
    )
    env[["annot"]][[pos]] <- l[["an"]]
    x <- names(l[["v"]])
  } else {
    x <- cvec_cs(x)
  }
  
  l <- rep(0,length(x))
  names(l) <- x
  env[["init"]][[pos]] <- as.list(l)
  return(NULL)
}

#' @export
handle_spec_block.specVCMT <- handle_spec_block.specCMT

#' @export
handle_spec_block.specCMTN <- function(x, ...) {
  cvec_cs(dump_opts(x))
}

# CAPTURE ----------------------------------------------------------------------

#' @export
handle_spec_block.specCAPTURE <- function(x, ...) {
  scrape_and_call(x, pass = "CAPTURE", narrow = TRUE, ...)
}

#' @param etas allows for block capture of ETAs in the simulated output;
#' this should be R code that will get parsed and evaluated; the result should 
#' be an integer-like vector which identifies which ETAs will be captured.
#' 
#' @rdname BLOCK_PARSE
CAPTURE <- function(x, env, pos = 1, annotated = FALSE, 
                    etas = NULL, ...) {
  if(annotated) {
    context <- env[["incoming_names"]][pos]
    context <- glue("parse annotated capture block ({context})")
    l <- parse_annot(
      x, novalue = TRUE, block = "CAPTURE", envir = env$ENV, 
      context = context
    )
    env[["annot"]][[pos]] <- l[["an"]]
    x <- names(l[["v"]])
  } else {
    x <- cvec_cs(x)
  }
  
  if(!is.null(etas)) {
    if(is.logical(etas)) {
      abort("`etas` must be text, not a logical value.")  
    }
    env[["capture_etas"]] <- c(env[["capture_etas"]], etas)
  } else {
    check_block_data(x, env, pos)
  }
  
  env[["capture"]][[pos]] <- x
  
  return(NULL)
}

# OMEGA /SIGMA -----------------------------------------------------------------

#' @export
handle_spec_block.specOMEGA <- function(x, ...) {
  scrape_and_call(
    x,
    pass="HANDLEMATRIX",
    def=list(oclass = "omegalist", type = "omega"),
    narrow = FALSE, ...
  )
}

#' @export
handle_spec_block.specSIGMA <- function(x, ...) {
  scrape_and_call(
    x,
    pass="HANDLEMATRIX",
    def=list(oclass = "sigmalist", type = "sigma"),
    narrow = FALSE, ...
  )
}

#' @rdname BLOCK_PARSE
HANDLEMATRIX <- function(x,
                         env,
                         pos = 1, 
                         annotated = FALSE,
                         object = NULL, 
                         as_object = FALSE,
                         name = "...",
                         type = NULL,
                         oclass = "", 
                         prefix = "", 
                         labels = NULL,
                         unlinked = FALSE, ...) {
  
  if(is.character(object)) {
    if(isTRUE(as_object)) {
      wstop("cannot have both @object and @as_object in a block")  
    }
    x <- object
    as_object <- TRUE
    envir <- env$ENV
  } else {
    check_block_data(x, env, pos)
    envir <- list()
  }
  
  anl <- grepl(":",x,fixed=TRUE)
  if(annotated & !as_object) {
    types <- charcount(x[anl],":")
    if(all(types==1)) {
      unlinked <- TRUE 
      novalue <- TRUE
    } else if(all(types==2)) {
      unlinked <- FALSE
      novalue <- FALSE
    } else {
      stop(
        "Ambigious or mixed annotations in ",
        paste0("$",toupper(type)),
        call.=FALSE
      )
    }
    
    l <- parse_annot(
      x[anl],
      name_value = FALSE,
      block = toupper(type),
      envir = env$ENV, 
      novalue = novalue
    )
    
    if(unlinked) {
      l[["v"]] <- as.numeric(cvec_cs(x[!anl])) 
    }
    
    d <- modMATRIX(l[["v"]], context = oclass, ...)
    labels <- l[["an"]][["name"]]
    env[["annot"]][[pos]] <- l[["an"]]
    
    if(unlinked & nrow(d) != length(labels)) {
      stop(
        "Annotated matrix in unlinked configuration is misspecified", 
        call. = FALSE
      )
    }
    
  } else {
    
    if(isTRUE(as_object)) {
      expect <- paste0(type, "list")
      expect <- c("matrix", expect)
      d <- evaluate_at_code(x, expect, toupper(type), pos, envir)
      if(is.null(labels)) {
        labels <- rownames(d)  
      }
    } else {
      if(any(anl)) x <- x[!anl]
      d <- modMATRIX(x, context = oclass, ...)
    }
  }
  
  if(nrow(d)==0) return(NULL)
  
  if(is.null(labels)) {
    labels <- rep(".", nrow(d))
  } else {
    labels <- paste0(prefix, cvec_cs(labels))
  }
  
  d <- setNames(list(d), name)
  
  x <- create_matlist(d, class = oclass, labels = list(labels))
  
  env[[type]][[pos]] <- x
  
  return(NULL)
}

# specTABLE --------------------------------------------------------------------

#' @export 
handle_spec_block.specTABLE <- function(x, env, ...) {
  pos <- attr(x, "pos")
  x <- dump_opts(x)
  
  check_block_data(x, env, pos)

  handle_warn_int_div(x, env, pos)

}

#' @export
handle_spec_block.specEVENT <- function(x, env, ...) {
  pos <- attr(x, "pos")
  x <- dump_opts(x)
  
  check_block_data(x, env, pos)
  
  handle_warn_int_div(x, env, pos)

}

# NMXML --------------------------------
#' @export
handle_spec_block.specNMXML <- function(x, env, ...) {
  x <- dump_opts(x)
  pos <- attr(x, "pos")
  x <- tolist(x, envir = env$ENV)
  x$env <- env
  xml <- do.call(nmxml, x)
  env[["param"]][[pos]] <- xml$theta
  env[["omega"]][[pos]] <- xml$omega
  env[["sigma"]][[pos]] <- xml$sigma
  env[["nm_import"]] <- c(env[["nm_import"]], xml[["file"]])
  return(NULL)
}

# NMEXT --------------------------------
#' @export
handle_spec_block.specNMEXT <- function(x, env, ...) {
  x <- dump_opts(x)
  pos <- attr(x, "pos")
  x <- tolist(x, envir = env$ENV)
  x$env <- env
  ext <- do.call(nmext, x)
  env[["param"]][[pos]] <- ext$theta
  env[["omega"]][[pos]] <- ext$omega
  env[["sigma"]][[pos]] <- ext$sigma
  env[["nm_import"]] <- c(env[["nm_import"]], ext[["file"]])
  return(NULL)
}


# PRED -------------------------------------------------------------------------

#' @export
handle_spec_block.specPRED <- function(x, env, ...) {
  pos <- attr(x, "pos")
  x <- scrape_opts(x)
  x$env <- env
  x$pos <- pos
  do.call("PRED", x)
}

PRED <- function(x, env, pos, ...) {
  if(any("MAIN"==env[["blocks"]])) {
    stop("$MAIN not allowed when $PRED is used", call.=FALSE)  
  }
  if(any("TABLE"==env[["blocks"]])) {
    stop("$TABLE not allowed when $PRED is used", call.=FALSE)  
  }
  if(any("PKMODEL"==env[["blocks"]])) {
    stop("$PKMODEL not allowed when $PRED is used",call.=FALSE)  
  }
  if(any("CMT"==env[["blocks"]])) {
    stop("$CMT not allowed when $PRED is used",call.=FALSE)  
  }
  if(any("INIT"==env[["blocks"]])) {
    stop("$INIT not allowed when $PRED is used",call.=FALSE)  
  }
  if(any("ODE"==env[["blocks"]])) {
    stop("$ODE not allowed when $PRED is used",call.=FALSE)  
  }
  handle_warn_int_div(x, env, pos)

}

# INCLUDE ----------------------------------------------------------------------

#' @export
handle_spec_block.specINCLUDE <- function(x, env, ...) { 
  
  x <- cvec_c_tr(dump_opts(x))
  
  pos <- attr(x, "pos")
  
  check_block_data(x, env, pos)
  
  if(any(grepl("[\"\']", x, perl = TRUE))) {
    stop("Items in $INCLUDE should not contain quotation marks.",call.=FALSE) 
  }
  
  if(any(!grepl("^.*\\.h$", x, perl = TRUE))) {
    warning(
      "$INCLUDE expects file names ending with '.h'",
      call.=FALSE,
      immediate.=TRUE
    ) 
  }
  
  x <- file.path(env[["project"]],x)
  
  if(!all(file_exists(x))) {
    message("Attempting to include:\n", paste0(" ", x, collapse = "\n"))
    stop(
      "All header files in $INCLUDE must exist in the project directory.",
      call.=FALSE
    ) 
  }
  
  return(x)
}

form_includes <- function(files) {
  if(is.null(files)) return(character(0))
  md <- tools::md5sum(files)
  paste0("#include \"", files, "\" // ", md)
}

# PLUGIN -----------------------------------------------------------------------

#' @export
handle_spec_block.specPLUGIN <- function(x, env, ...) {
  
  x <- unique(cvec_c_tr(x))
  
  pos <- attr(x,"pos")
  
  check_block_data(x, env, pos)
  
  if(length(x) ==0) return(list())
  
  return(x)
}

# TRANSIT ----------------------------------------------------------------------
# nocov start
#' @export
handle_spec_block.specTRANSIT <- function(x, env, ...) {
  x <- scrape_opts(x, narrow=FALSE)
  x$env <- env
  x$pos <-  attr(x,"pos")
  do.call("TRANSIT",x)
}

TRANSIT <- function(x,env, n, tr, name = "TRANSIT", pos=1) {
  nto <- get_length(env$init)
  cmtn <- nto  + seq(n)
  init <- as.list(vector("numeric", n))
  cmt <- paste0(name, cmtn)
  cmt[1] <- paste0("a",name)
  cmt[length(cmt)] <- paste0("z",name)
  names(init) <- cmt
  dx <- paste0("dxdt_", cmt, " = ")
  eq <- c()
  for(i in seq_along(cmt)) {
    if(i==1) {
      a <- "0.0"
    } else {
      a <- cmt[i-1]
    }
    b <- cmt[i]
    this_rhs <- paste0(tr, "*(", a, "-", b,");")
    eq <- c(eq,this_rhs)
  }
  env[["ode"]][[pos]] <- paste0(dx,eq)
  env[["init"]][[pos]] <- init
  return(NULL)
}
# nocov end

# PKMODEL ----------------------------------------------------------------------

#' @export
handle_spec_block.specPKMODEL <- function(x, env, ...) {
  pos <- attr(x,"pos")
  x <- scrape_opts(x, narrow=FALSE)
  x$env <- env
  x$pos <-  pos
  do.call("PKMODEL",x)
}

#' Parse PKMODEL BLOCK data
#'
#' @param cmt compartment names as comma-delimited character.
#' @param ncmt number of compartments; must be 1 (one-compartment,
#' not including a depot dosing compartment), 2 (two-compartment model,
#' not including a depot dosing compartment), or 3 (three-compartment model,
#' not including a depot dosing compartment).
#' @param depot logical indicating whether to add depot compartment.
#' @param advan ADVAN subroutine number; can be 1, 2, 3, 4, 11, or 12; when
#' specified, `ncmt` and `depot` are derived from the ADVAN number and the 
#' appropriate compartments are registered to the model unless specified 
#' elsewhere (see **Details**).
#' @param trans the parameterization for the PK model; must be 1, 2, 4, or 11.
#' @param auc logical; if `TRUE`, the model has one extra, trailing 
#' compartment (named `AUC` unless you name compartments yourself; see 
#' **Details**) that accumulates the area under the central compartment concentration 
#' curve.
#' @param env parse environment.
#' @param pos block position number.
#' @param ... not used.
#' 
#' @details
#' When using `$PKMODEL`, certain symbols must be defined in the
#' model specification depending on the value of `ncmt`, `depot`
#' and `trans`.
#'
#' - `ncmt` 1, `depot FALSE`, trans 2: `CL`,  `V`
#' - `ncmt` 1, `depot TRUE` , trans 2: `CL`,  `V`, `KA`
#' - `ncmt` 2, `depot FALSE`, trans 4: `CL`, `V1`,  `Q`, `V2`
#' - `ncmt` 2, `depot TRUE` , trans 4: `CL`, `V2`,  `Q`, `V3`, `KA`
#' - `ncmt` 3, `depot FALSE`, trans 4: `CL`, `V1`, `Q2`, `V2`, `Q3`, `V3`
#' - `ncmt` 3, `depot TRUE` , trans 4: `CL`, `V2`, `Q3`, `V3`, `KA`, `Q4`,
#'   `V4`
#'
#' If `trans=11` is specified, use the symbols listed above for the
#' `ncmt` / `depot` combination, but append `i` at the end
#' (e.g. `CLi` or `Q2i` or `KAi`).
#'
#' If `trans=1`, the user must utilize the following symbols:
#'
#' - `pred_CL` for clearance
#' - `pred_V`  or `pred_V2` for central compartment volume of distribution
#' - `pred_Q`  for intercompartmental clearance
#' - `pred_V3` for peripheral compartment volume of distribution
#' - `pred_KA` for absorption rate constant
#' - `pred_Q2`  for second intercompartmental clearance (3-cmt)
#' - `pred_VP2` or `pred_V4` for second peripheral compartment volume of
#'   distribution (3-cmt)
#'
#' When `advan` is supplied by the user, default compartments are registered
#' in the model unless specified elsewhere. Compartment names are `A1`, `A2`, 
#' etc. to the number of compartments for the specified `advan`. These 
#' compartments will _not_ be added in case (1) the model contains a `$CMT` 
#' block (2) the model contains a `$INIT` block or (3) no compartments have 
#' been registered in the model at the time `$PKMODEL` is processed (for 
#' example, via `$YAML`). 
#'
#' When `auc = TRUE`, one extra compartment is added after the PK 
#' compartments and named `AUC`. To use other names, add a `$CMT` (or `$INIT`) 
#' block (or pass `cmt`) listing _all_ compartments with the AUC compartment 
#' last; `$PKMODEL` only checks the number of compartments, not their names. 
#' With `auc = FALSE` the number of compartments must match the PK model 
#' exactly.
#'
#' The AUC is held at its current value (not accumulated) while advancing 
#' to steady state; this matches an ODE AUC compartment with `dxdt_AUC` set 
#' to zero when `SS_ADVANCE` is true, including for `ss = 2`, where the 
#' incoming state is added to the steady-state amounts as for any other 
#' compartment. The AUC compartment can be turned off (and cleared) with an 
#' `evid = 2` record and negative `cmt`.
#'
#' Doses into the AUC compartment are discouraged because the AUC is derived 
#' from the amounts in the PK compartments. A bolus dose into the AUC 
#' compartment is supported: it is added to the AUC amount and gives the 
#' correct result. An infusion into the AUC compartment is not supported and 
#' results in an error.
#'
#' @examples
#' \dontrun{
#' code <- '
#' $PARAM CL = 1, V2 = 20, Q = 2, V3 = 10, KA = 1
#' $PKMODEL advan = 4, auc = TRUE
#' '
#' mod <- mcode("pk2-auc-example", code)
#'
#' code <- '
#' $PARAM CL = 1, V2 = 20, Q = 2, V3 = 10, KA = 1
#' $PKMODEL ncmt = 2, depot = TRUE, cmt = "GUT CENT PERIPH"
#' '
#' mod <- mcode("pk2-example", code)
#'
#' code <- '
#' $PARAM CL = 1, V2 = 20, Q3 = 2, V3 = 10, Q4 = 0.5, V4 = 50, KA = 1
#' $PKMODEL advan = 12
#' '
#' mod <- mcode("advan12-example", code)
#' }
#'
#' @seealso [LINCMT], [BLOCK_PARSE]
#' @md
PKMODEL <- function(ncmt = 1, depot = FALSE, cmt = NULL, advan = NULL,
                    trans = NULL, auc = FALSE, env = list(), pos = 1, ...) {
  
  auc <- isTRUE(auc)
  if(is.numeric(advan)) {
    if(!(advan %in% c(1, 2, 3, 4, 11, 12))) {
      msg <- "advan must be 1, 2, 3, 4, 11, or 12."
      if(advan == 5) {
        msg <- paste(msg, "For a general linear model (ADVAN5) use $LINCMT.")
      }
      stop(msg, call. = FALSE)
    }
    # Non-depot compartments --------------------------------------------
    ncmt <- switch(
      as.character(advan),
      "1"  = 1L,  "2" = 1L, 
      "3"  = 2L,  "4" = 2L, 
      "11" = 3L, "12" = 3L
    )
    depot <- advan %in% c(2, 4, 12)
  }
  if(is.character(cmt)) {
    # Same as $CMT: the user names every compartment, including AUC; 
    # check_pkmodel() validates the count; only infer ncmt when not supplied
    cmt <- cvec_cs(cmt)
    if(is.null(advan) && missing(ncmt)) {
      ncmt <- length(cmt) - as.integer(depot) - as.integer(auc)
    }
    init <- as.list(vector(mode = "numeric", length = length(cmt)))
    names(init) <- cmt
    env[["init"]][[pos]] <- init
  }
  # Register standard compartments if none are found ---------------------
  no_init <- !any(c("INIT", "CMT") %in% env$incoming_names)
  no_init <- no_init && all(sapply(env$init, is.null))
  if(no_init) {
    total <- ncmt + as.integer(depot)
    cmt <- paste0("A", seq(total))
    if(auc) cmt <- c(cmt, "AUC")
    init <- as.list(vector(mode = "numeric", length = length(cmt)))
    names(init) <- cmt
    env[["init"]][[pos]] <- init
  }
  # ----------------------------------------------------------------------
  if(is.null(trans)) {
    trans <- pick_trans(ncmt, depot)
  }
  if(is.null(advan)) {
    advan <- pick_advan(ncmt, depot)
  }
  stopifnot(ncmt %in% c(1L, 2L, 3L))
  return(list(advan = advan, trans = trans, n = ncmt, auc = auc))
}

#' Solve a linear compartment model by matrix exponential
#'
#' Use `$LINCMT` to specify a general linear compartment model with transfer
#' and elimination rate constants, as in NONMEM's ADVAN5. By default, mrgsolve
#' uses the matrix exponential (`solver = "expm"`) to advance all compartments
#' together from one record to the next.
#'
#' @details
#' mrgsolve combines the equations generated from the rate constants with
#' any derivative code in `$LINCMT` to form a system of ordinary differential
#' equations (ODEs). At the start of each advance, the `"expm"` solver
#' evaluates these derivatives to construct the system matrix and identify
#' constant inputs. It then uses the matrix exponential to calculate the
#' compartment amounts at the end of the interval without taking numerical
#' integration steps.
#'
#' Select `solver = "expm_full"` to use the direct matrix exponential on
#' every interval. The settings `rtol`, `atol` and `maxsteps` do not apply
#' to either matrix exponential solver.
#' You can also select an ODE solver explicitly to integrate the same
#' equations numerically.
#'
#' The `$LINCMT` block takes no arguments. Leave it empty when the rate
#' constants fully describe the model. Use the optional body for additional
#' derivative code. A model can have only one `$LINCMT` block and cannot
#' combine it with `$ODE`, `$DES`, `$PKMODEL`, `$PRED`, `$VCMT` or `$TRANSIT`.
#'
#' **Requirements for the matrix exponential**
#'
#' Each derivative must be a linear combination of compartment amounts,
#' optionally plus a constant input such as an infusion. Coefficients and
#' inputs must remain constant during each advance. They can change at
#' record times, for example when a covariate changes clearance.
#'
#' With an empty block, the generated equations multiply compartment amounts
#' by stored rate constants, so the model meets these requirements. mrgsolve
#' does **not** check code you add to the block. A nonlinear term such as
#' `dxdt_A = -CL * A * A;`, saturable elimination, or a coefficient that
#' varies continuously with `SOLVERTIME` violates the assumptions and can
#' return a plausible but incorrect result from `"expm"` without any
#' error or warning. Whether the system is linear is the model author's
#' responsibility. Select an ODE solver explicitly for nonlinear extensions.
#' Direct references to `SOLVERTIME` (or `T` with the nm-vars plugin) in the
#' block require an ODE solver. Derivatives are evaluated at hypothetical
#' amounts, so keep the block free of side effects.
#'
#' **Compartments**
#' 
#' Declare the compartments with `$CMT` or `$INIT`. They are numbered in the 
#' order they are declared.
#' 
#' **Rate constants**
#' 
#' Rate constants follow NONMEM's `K<from><to>` convention. For example,
#' `K12` specifies transfer from compartment 1 to compartment 2. The generated
#' equation for each compartment gives the total inflow minus the total outflow.
#'
#' **Use `Ki0` for elimination from compartment `i`** so that appending
#' compartments preserves the meaning of the rate constant. The output
#' compartment can also be numbered `n + 1`, where `n` is the number of
#' declared compartments. With `$CMT CENT PERIPH`, both `K10` and `K13`
#' denote elimination from `CENT`. If you append `AUC` as compartment 3,
#' `K13` now specifies transfer from `CENT` to `AUC`, while `K10` still
#' specifies elimination from `CENT`.
#'
#' The output compartment is implicit. mrgsolve does not automatically
#' accumulate the amount eliminated in a simulation output column.
#'
#' - Define rate constants in `$PARAM`, `$FIXED`, or as a variable in
#'   `$GLOBAL`, `$PREAMBLE` or `$MAIN` (e.g., `double K10 = CL/V;`, or an
#'   `autodec` variable assigned in `$MAIN`). They must be available before
#'   derivative evaluation. Defining a rate in `$LINCMT`, `$TABLE` or `$EVENT`
#'   is an error. Avoid `#define` for rate constants, even for numeric
#'   literals. A macro can go undetected and its flow can be omitted from
#'   the generated equations. For example, define `double K10 = CL/V;` in
#'   `$MAIN`.
#' - The letter `T` separates the two compartment numbers (e.g., `K1T12`, 
#'   `K12T1`, `K10T0`). It is optional when the name can be read only one way
#'   given the number of compartments. `K12` is always 1 to 2, but with 11 
#'   compartments `K111` is either `K1T11` or `K11T1`, so it is an error and 
#'   you must write one of those.
#' - Each flow can be defined only once (`K12` and `K1T2` can't both appear) 
#'   and a flow can't be from a compartment to itself.
#' 
#' **Code in the block**
#' 
#' The body of `$LINCMT` follows the generated equations in the derivative 
#' function. Use it to add compartments that are not part of the transfer 
#' network (e.g., an `AUC` compartment) or to modify the generated balances. 
#' An assignment with `=` replaces the generated derivative for that 
#' compartment; use `+=` or `-=` to modify it. The generated equations are 
#' available from `as.list(mod)[["lincmt"]]` or `mod$lincmt`.
#' 
#' For example, declare `AUC` in `$CMT` and write `dxdt_AUC = CENT/V2;`
#' in `$LINCMT`. With `V2` fixed during each advance, this derivative is
#' linear in `CENT`. The same matrix exponential that advances the drug
#' amounts also accumulates AUC.
#'
#' **Using an ODE solver**
#'
#' To compare solutions, use `solver(mod, "lsoda")` to integrate the same
#' equations numerically. You can also select an ODE solver in `$SET` or
#' when calling `mread()`. If you extend the generated equations with
#' nonlinear terms, select an ODE solver explicitly. mrgsolve does not
#' switch solvers automatically. See [solversettings].
#'
#' @examples
#' \dontrun{
#' # Two-compartment model with first-order absorption
#' code <- '
#' $PARAM CL = 1, V2 = 20, Q = 2, V3 = 10, KA = 1
#' $CMT EV CENT PERIPH
#' 
#' $MAIN
#' double K12 = KA;
#' double K20 = CL/V2;
#' double K23 = Q/V2;
#' double K32 = Q/V3;
#' 
#' $LINCMT
#' 
#' $TABLE
#' capture CP = CENT/V2;
#' '
#' mod <- mcode("lincmt-example", code)
#' solver(mod)  # "expm"
#' 
#' # Add an AUC compartment; hold it while advancing to steady state
#' code <- '
#' $PARAM CL = 1, V2 = 20, Q = 2, V3 = 10, KA = 1
#' $CMT EV CENT PERIPH AUC
#' 
#' $MAIN
#' double K12 = KA;
#' double K20 = CL/V2;
#' double K23 = Q/V2;
#' double K32 = Q/V3;
#' 
#' $LINCMT
#' dxdt_AUC = SS_ADVANCE ? 0.0 : CENT/V2;
#' '
#' mod <- mcode("lincmt-auc-example", code)
#' mrgsim_e(mod, ev(amt = 100), end = 24)
#' }
#'
#' @seealso [PKMODEL()], [solversettings], [BLOCK_PARSE]
#' @name LINCMT
#' @md
NULL

## Collect PKMODEL information; hopefully will be deprecating ADVAN2 and ADVAN4 soon
collect_subr <- function(x, what = "PKMODEL", lincmt = FALSE) {
  
  if("PRED" %in% names(x)) {
    ans <- list(advan = 0, trans = 0, n = 0)
    return(ans)
  }
  
  # $LINCMT (which can't be combined with $PKMODEL) defaults to the matrix 
  # exponential solver; everything else defaults to the ODE solver
  advan <- if(lincmt) GLOBALS$SOLVERS[["expm"]] else GLOBALS$SOLVERS[["lsoda"]]
  ans <- list(advan = advan, trans = 1)
  
  y <- x[names(x) %in% what]
  
  if(length(y) >  1) {
    stop("Only one $PKMODEL block is allowed.",call.=FALSE)
  }
  if(length(y) == 0) return(ans)
  ## Get rid of this once ADVANn are deprecated
  if(names(y) %in% c("PKMODEL")) {
    ans <- y[[1]]
  }
  if(ans[["advan"]] != 13) {
    if(any(is.element(c("VCMT"),names(x)))) {
      stop("Found $VCMT and $PKMODEL in the same control stream.")
    }
    if(any(is.element("ODE", names(x)))) {
      stop("Found $ODE and $PKMODEL in the same control stream.")
    }
  }
  adv <- ans[["advan"]]
  if(adv %in% c(11, 12)) {
    ans[["n"]] <- adv - 8L  # 11->3, 12->4
  } else {
    ans[["n"]] <- adv - as.integer(adv > 2)
  }
  return(ans)
}

dosing_cmts <- function(x, what) {
  if(!is.character(x)) return(character(0))
  x <- unlist(strsplit(x,"\n",fixed=TRUE),use.names=FALSE)
  m <- regexpr("(ALAG|F|R|D)\\_[^= ]+", x, perl=TRUE)
  m <- regmatches(x,m)
  m <- unique(sub("^(ALAG|F|R|D)\\_", "",m))
  m <- intersect(m,what)
  return(m)
}

# Picks the default trans
pick_trans <- function(ncmt,depot) {
  advan <- pick_advan(ncmt,depot)
  switch(as.character(advan),
         "1" = 2,
         "2" = 2,
         "3" = 4,
         "4" = 4,
         "11" = 4,
         "12" = 4
  )
}

# Picks advan based on ncmt and depot status
pick_advan <- function(ncmt,depot) {
  if(ncmt == 3) return(11L + as.integer(depot))
  ncmt + as.integer(depot) + as.integer(ncmt==2)
}

check_pred_symbols <- function(x,code) {
  p <- Pars(x)
  code <- unlist(get_tokens(code,TRUE))
  have <- unique(c(p,code))
  
  if(x@trans==1) return(invisible(NULL))
  
  need <- GLOBALS$ADVAN_PARMS[[as.character(x@advan)]]
  # assuming error checking has already processed for a valid advan,
  # however could add error check here with if (is.null(need)) {stop(...)}
  if(x@trans==11) need <- paste0(need,"i")
  if(!all(need %in% have)) {
    diff <- setdiff(need,have)
    stop(GLOBALS$PKMODEL_NOT_FOUND,paste(diff, collapse=","),call.=FALSE)
  }
  return(invisible(NULL))
}

# YAML -------------------------------------------------------------------------
# nocov start
#' @export
handle_spec_block.specYAML <- function(x, env, ...) {
  
  if(!requireNamespace("yaml", quietly = TRUE)) {
    stop(
      "the yaml package must be installed to process YAML blocks.",
      call.=FALSE
    )
  }
  pos <- attr(x,"pos")
  x <- paste0(x, collapse = "\n")  
  x <- yaml::yaml.load(x, eval.expr = TRUE)
  annotated3 <- function(value = 0, descr = '.', unit = '.') {
    tibble(value = value, descr = descr, unit = unit)
  }
  annotated2 <- function(descr = '.', unit = '.') {
    annotated3(value = NA_real_, descr, unit)
  }
  handle_annotated <- function(data, what, block) {
    x <- lapply(data, as.list)
    x <- lapply(x, FUN = do.call, what = what) 
    x <- bind_rows(x)
    label <-  names(data) 
    if(is.null(label) & is.character(data)) label <- data
    mutate(x, block = block, name = label)
  }
  names(x) <- tolower(names(x))
  pars <- handle_annotated(x$param, annotated3, "PARAM")
  cmt <- handle_annotated(x$cmt, annotated2,"CMT")
  cmt <- mutate(cmt, value = 0)
  init <- handle_annotated(x$init, annotated3, "INIT")
  out <- handle_annotated(x$capture, annotated2, "CAPTURE")
  ann <- bind_rows(pars,cmt,init,out)
  ann <- select(ann, c("block","name","descr","unit"))
  parameters <- setNames(as.list(pars[["value"]]),pars[["name"]])
  compartments <- setNames(as.list(cmt[["value"]]),cmt[["name"]])
  initials <- setNames(as.list(init[["value"]]),init[["name"]])
  initials <- c(compartments,initials)
  outputs <- out[["name"]]
  env[["annot"]][[pos]] <- ann
  if(nrow(pars) > 0) env[["param"]][[pos]] <- parameters
  if(length(initials) > 0) env[["init"]][[pos]] <- initials
  if(nrow(out) > 0) env[["capture"]][[pos]] <- outputs
  return(invisible(NULL))
}
# nocov end

# NAMESPACE --------------------------------------------------------------------

#' @export
handle_spec_block.specNAMESPACE <- function(x,...) {
  scrape_and_call(x,pass="NAMESPACE",narrow=FALSE,...)
}

NAMESPACE <- function(x,env,name,unnamed=FALSE,pos=1,...) {
  if(unnamed) name <-  NULL
  env[["namespace"]][[pos]] <- wrap_namespace(x,name)
  return(NULL)
}

# ODE --------------------------------------------------------------------------

#' @export
handle_spec_block.specODE <- function(x, env, ...) {
  pos <- attr(x,"pos")
  con <- scrape_opts(
    x,
    def = list(audit = TRUE),
    allow_multiple = TRUE
  ) 
  x <- con[["x"]]
  if(isTRUE(con[["code"]])) {
    x <- eval(parse(text = x), envir = env$ENV)   
  }
  re <- "\\bETA\\([0-9]+\\)"
  chk <- grepl(re, x)
  if(any(chk)) {
    ode <- env$incoming_names[pos]
    er1 <- "ETA(n) is not allowed in {ode} block:"
    er1 <- as.character(glue(er1))
    er2 <- paste0("\n * ", x[which(chk)])
    stop(er1, er2, call.=FALSE)
  }
  if("param" %in% names(con)) {
    env[["param"]][[pos]] <- tolist(con[["param"]])
  }
  env[["audit_dadt"]] <- isTRUE(con[["audit"]])
  
  handle_warn_int_div(x, env, pos)

}

# PREAMBLE --------------------------------------------------------------------

#' @export
handle_spec_block.specPREAMBLE <- function(x, env, ...) {
  pos <- attr(x, "pos")
  x <- dump_opts(x)
  
  handle_warn_int_div(x, env, pos)

}

# MAIN -------------------------------------------------------------------------

#' @export
handle_spec_block.specMAIN <- function(x,env,...) {
  pos <- attr(x, "pos")
  x <- scrape_opts(x, def = list(check_modeled_infusions = TRUE))
  env$check_modeled_infusions <- isTRUE(x$check_modeled_infusions)
  
  handle_warn_int_div(x$x, env, pos)

}

# BLOCK ------------------------------------------------------------------------

#' @export
handle_spec_block.specBLOCK <- function(x,env,...) {
  a <- tolist(x)
  x <- scrape_opts(x, narrow=FALSE)
  x$env <- env
  x$pos <-  attr(x,"pos")
  do.call("BLOCK",x)
}

BLOCK <- function(x, env, type, code = NULL, get = NULL, ...) {
  x <- structure(.Data=code, class=paste0("spec",type),pos=1)
  handle_spec_block(x,env)
}

handle_SET <- function(spec) {
  ans <- tolist(dump_opts(spec[["SET"]]))
  valid <- c(GLOBALS$UPDATE_ALL, GLOBALS$SET_EXTRA, GLOBALS$SET_ARGS)
  incoming <- charmatch(names(ans), valid)
  bad <- which(is.na(incoming) | incoming == 0)
  if(!length(bad)) {
    return(ans)  
  }
  if(length(bad) > 1) { 
    msg <- "The $SET block cannot handle these items:"
  } else {
    msg <- "The $SET block cannot handle this item:"
  }
  bad <- names(ans)[bad]
  names(bad) <- rep("x", length(bad))
  abort(msg, body = bad, call = caller_env())
}
