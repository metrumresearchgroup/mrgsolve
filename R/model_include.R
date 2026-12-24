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

includes <- new.env()
plugins <- new.env()
plugins[[".depends"]] <- list(
  "mrgx" = "Rcpp", 
  "nm-like" = c("nm-vars", "autodec", "semicolons")
)

include_order <- c("RcppArmadillo", "Rcpp","BH", "mrgx")

get_plugins <- function(spec, env) {
  what <- unname(do.call("c", spec[names(spec)=="PLUGIN"]))
  what <- c(cvec_cs(what), "base")
  what <- unique(c(get_depends(what), what))
  if(all(c("Rcpp", "RcppArmadillo") %in% what)) {
    what <- what[what != "Rcpp"] 
  }
  x <- lapply(what, get_plugin)
  names(x) <- s_pick(x, "name")
  # TODO: register other plugins if needed
  env[["using_nm-vars"]] <- "nm-vars" %in% names(x)
  if("semicolons" %in% names(x)) {
    env[["convert_semicolons"]] <- TRUE
    if(!env[["using_nm-vars"]]) {
      msg <- "`semicolons` only works with the `nm-vars` plugin"
      body <- c(
        v = "using the `semicolons` plugin", 
        x = "not using the `nm-vars` plugin"
      )
      warn(message = msg, body = body)
    }
  }
  x
}

get_depends <- function(what) {
  what <- intersect(what, names(plugins[[".depends"]]))
  unlist(plugins[[".depends"]][what], use.names = FALSE)
}

get_plugin <- function(what) {
  if(identical(what, "lincmt")) {
    wstop(
      "$PLUGIN lincmt was replaced by a $LINCMT block; remove the plugin ",
      "and rename $ODE to $LINCMT (or add an empty $LINCMT block)."
    )
  }
  if(!exists(what,plugins)) {
    wstop("plugin ", what, " could not be found.")
  }
  plugins[[what]]
}

plugin_code <- function(x, mod) {
  if(is.null(x)) return(NULL)
  code <- s_pick(x,"code")
  if("paramset" %in% names(x)) {
    hfile <- glue("{mod@model}-plugin-paramset.h")
    writeLines(make_paramset_class(mod), con = hfile)
    code <- c(code, glue('#include "{hfile}"'))
  }
  code
}

plugin_using <- function(x) {
  if(is.null(x)) return(NULL)
  s_pick(x, "using")
}

plugin_names <- function(x) {
  if(is.null(x)) return("// NO PLUGINS")
  x <- s_pick(x,"name")
  paste0("// PLUGINS: ", paste(x, collapse=" "))
}

make_clink <- function(x,clink) {
  if(is.null(x)) return(NULL)
  link <- unique(s_pick(x,"linkto"))
  link <- sapply(link,function(ln) {
    pkg <- dirname(ln)
    subdir <- basename(ln)
    y <- system.file(subdir, package = pkg)
    if(!nzchar(y)) {
      stop(glue("couldn't find package {pkg}"))
    }
    build_path(y)
  })
  link <- c(link, build_path(clink))
  if(length(link)==0) return("")
  paste(paste0("-I\"", unique(link), "\""), collapse = " ")
}

set_clink <- function(x,clink=NULL,...) {
  if(is.null(x) & is.null(clink)) return(invisible(NULL))
  Sys.setenv(CLINK_CPPFLAGS = make_clink(x,clink)) 
}

set_pkg_cxxflags <- function(x,CXX = NULL,...) {
  if(is.null(x)) return(NULL)
  cxx <- c(s_pick(x, "pkg_cxxflags"),CXX)
  if(is.null(cxx)) return(NULL)
  Sys.setenv(PKG_CXXFLAGS = paste0(cxx, collapse=" "))
}

make_libs <- function(x) {
  if(is.null(x)) return(NULL)
  libs <- unique(s_pick(x,"libs"))
  paste0(libs, collapse=" ")
}

set_libs <- function(x) {
  if(is.null(x)) return(invisible(NULL))
  Sys.setenv(PKG_LIBS = make_libs(x)) 
}

set_nodos <- function() {
  Sys.setenv(CYGWIN = "nodosfilewarning") 
}

set_up_env <- function(x,...) {
  restore <- get_restore()
  set_nodos()
  if(!is.null(x)) {
    set_clink(x,...)
    set_libs(x) 
    set_pkg_cxxflags(x,...)
  }
  return(restore)
}

get_restore <- function(what=c("PKG_LIBS", "CYGWIN", "CLINK_CPPFLAGS", "PKG_CXXFLAGS")) {
  as.list(Sys.getenv(what, unset=NA)) 
}

do_restore <- function(restore) {
  unset <- sapply(restore, is.na)
  if(any(!unset))  do.call(Sys.setenv,restore[!unset])
  if(any(unset))   Sys.unsetenv(names(restore[unset]))
}

plugins[["base"]] <- list(
  linkto="mrgsolve/base", name="base"
)

plugins[["mrgx"]] <- list(
  linkto="mrgsolve/mrgx",
  code='#include "mrgx.h"\n',name="mrgx"
)

plugins[["tad"]] <- list( 
  using = '#include "mrgsolve-tad.h"\n', name = "tad"  
)

plugins[["Rcpp"]] <- list(
  code = "#include <Rcpp.h>\n",
  linkto = "Rcpp/include", name="Rcpp"
)
# nocov start
plugins[["RcppEigen"]] <- list(
  code = "#include <RcppEigen.h>\n",
  linkto = c("Rcpp/include","RcppEigen/include"), name="RcppEigen"
)

plugins[["RcppArmadillo"]] <- list(
  name="RcppArmadillo",
  libs = c("$(LAPACK_LIBS)", "$(BLAS_LIBS)", "$(FLIBS)"),
  code="#define ARMA_DONT_USE_CXX11\n#include <RcppArmadillo.h>\n#define NDEBUG 1\n",
  linkto = c("Rcpp/include", "RcppArmadillo/include")
)

plugins[["BH"]] <- list(
  linkto = "BH/include", name = "BH"
)

plugins[["CXX11"]] <- list(
  pkg_cxxflags = "-std=c++11", name = "CXX11"    
)

plugins[["N_CMT"]] <- list(
  all = TRUE, name = "N_CMT"  
)

plugins[["nm-vars"]] <- list(
  name = "nm-vars",
  code  = c("// nm-vars plugin", "#define _MRGSOLVE_USING_NM_VARS_")
)

plugins[["autodec"]] <- list(
  name = "autodec", code = "// auto-dec plugin"
)

plugins[["evtools"]] <- list(
  name = "evtools", 
  using = c('#include "mrgsolve-evtools.h"', 
            '#include "mrgsolve-evtools-regimen.h"')
)

plugins[["semicolons"]] <- list(
  name = "semicolons"
)

plugins[["paramset"]] <- list(
  name = "paramset"
)

plugins[["nm-like"]] <- list(
  name = "nm-like"
)

# nocov end
