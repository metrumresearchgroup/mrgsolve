// Copyright (C) 2013 - 2026  Metrum Research Group
//
// This file is part of mrgsolve.
//
// mrgsolve is free software: you can redistribute it and/or modify it
// under the terms of the GNU General Public License as published by
// the Free Software Foundation, either version 2 of the License, or
// (at your option) any later version.
//
// mrgsolve is distributed in the hope that it will be useful, but
// WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.
//
// You should have received a copy of the GNU General Public License
// along with mrgsolve.  If not, see <http://www.gnu.org/licenses/>.

/**
 * @mainpage
 *
 * Documentation for `mrgsolve` `C++` code.
 * 
 * @section interface User Interface
 * 
 * To see functions available in the `mrgx` plugin, see the
 * `mrgx` module <a href="group__mrgx.html">here</a>.
 * 
 * See the <a href="classdatabox.html">databox</a> class for documentation 
 * around the <code>self</code> object.
 * 
 * See the <a href="classmrgsolve_1_1tadose.html">tadose</a> class for
 * documentation around using `tadose` objects to calculate time after dose
 * for specific dosing compartments. 
 * 
 * The <a href="modelheader_8h.html">modelheader.h</a> file is included at the 
 * top of every model as well as <a href="mrgsolv_8h.html">mrgsolv.h</a>. 
 * 
 * @section technical Technical Documentation
 * 
 * The main simulation function is DEVTRAN().
 *
 *
 */

#include "RcppInclude.h"
#include "mrgsolv.h"

#define CALLDEF(name, n)  {#name, (DL_FUNC) &name, n}

RcppExport SEXP _mrgsolve_dcorr(SEXP);
RcppExport SEXP _mrgsolve_get_tokens(SEXP);
RcppExport SEXP _mrgsolve_MVGAUSS(SEXP,SEXP);
RcppExport SEXP _mrgsolve_DEVTRAN(SEXP,SEXP,SEXP,SEXP,SEXP);
RcppExport SEXP _mrgsolve_SUPERMATRIX(SEXP,SEXP);
RcppExport SEXP _mrgsolve_MAKEMATRIX(SEXP);
RcppExport SEXP _mrgsolve_TOUCH_FUNS(SEXP,SEXP);
RcppExport SEXP _mrgsolve_ODE_JACOBIAN(SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP);
RcppExport SEXP _mrgsolve_ODE_STIFFNESS(SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP,SEXP);
RcppExport SEXP _mrgsolve_EXPAND_EVENTS(SEXP,SEXP,SEXP);
RcppExport SEXP _mrgsolve_EXPAND_OBSERVATIONS(SEXP,SEXP,SEXP,SEXP);
RcppExport SEXP _mrgsolve_convert_pow_impl(SEXP,SEXP);
RcppExport SEXP _mrgsolve_warn_int_div_impl(SEXP,SEXP);
RcppExport SEXP _mrgsolve_convert_fort_if_impl(SEXP);
RcppExport SEXP _mrgsolve_convert_semicolons_impl(SEXP);
RcppExport SEXP _mrgsolve_mat2df(SEXP,SEXP);

RcppExport void _model_housemodel_main__(MRGSOLVE_INIT_SIGNATURE);
RcppExport void _model_housemodel_ode__(MRGSOLVE_ODE_SIGNATURE);
RcppExport void _model_housemodel_table__(MRGSOLVE_TABLE_SIGNATURE);
RcppExport void _model_housemodel_config__(MRGSOLVE_CONFIG_SIGNATURE);
RcppExport void _model_housemodel_event__(MRGSOLVE_EVENT_SIGNATURE);

static R_CallMethodDef callEntryPoints[]  = {
  CALLDEF(_mrgsolve_get_tokens,1),
  CALLDEF(_mrgsolve_MVGAUSS,2),
  CALLDEF(_mrgsolve_DEVTRAN,5),
  CALLDEF(_mrgsolve_SUPERMATRIX,2),
  CALLDEF(_mrgsolve_MAKEMATRIX,1),
  CALLDEF(_mrgsolve_TOUCH_FUNS,2),
  CALLDEF(_mrgsolve_ODE_JACOBIAN,7),
  CALLDEF(_mrgsolve_ODE_STIFFNESS,11),
  CALLDEF(_mrgsolve_EXPAND_EVENTS,3),
  CALLDEF(_mrgsolve_EXPAND_OBSERVATIONS,4),
  CALLDEF(_mrgsolve_dcorr,1),
  CALLDEF(_mrgsolve_convert_pow_impl,2),
  CALLDEF(_mrgsolve_warn_int_div_impl,2),
  CALLDEF(_mrgsolve_convert_fort_if_impl,1),
  CALLDEF(_mrgsolve_convert_semicolons_impl,1),
  CALLDEF(_mrgsolve_mat2df,2),
  CALLDEF(_model_housemodel_main__,MRGSOLVE_INIT_SIGNATURE_N),
  CALLDEF(_model_housemodel_ode__,MRGSOLVE_ODE_SIGNATURE_N),
  CALLDEF(_model_housemodel_table__,MRGSOLVE_TABLE_SIGNATURE_N),
  CALLDEF(_model_housemodel_event__,MRGSOLVE_EVENT_SIGNATURE_N),
  CALLDEF(_model_housemodel_config__,MRGSOLVE_CONFIG_SIGNATURE_N),
  {NULL, NULL, 0}
};

RcppExport void R_unload_mrgsolve(DllInfo *dll) {} 

RcppExport void R_init_mrgsolve(DllInfo* dll) {
  R_registerRoutines(dll,NULL,callEntryPoints,NULL,NULL);
  R_useDynamicSymbols(dll, FALSE);
}

#undef CALLDEF
