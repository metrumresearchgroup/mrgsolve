# Time mrgsim() workloads against one build of mrgsolve
#
# Usage (from the package root):
#
#   Rscript inst/maintenance/devtran-timing.R <lib> [label] [times]
#
# <lib> is a library containing the mrgsolve build to time; it is put at
# the front of .libPaths(). Prints one line per workload: label, workload,
# median and min time in ms. For an A/B comparison, install the two builds
# into separate libraries and alternate runs, e.g.
#
#   for i in 1 2 3; do
#     Rscript inst/maintenance/devtran-timing.R lib-base base
#     Rscript inst/maintenance/devtran-timing.R lib-new  new
#   done

args <- commandArgs(trailingOnly = TRUE)
lib <- args[1]
label <- if(length(args) > 1) args[2] else basename(lib)
times <- if(length(args) > 2) as.integer(args[3]) else 15L

.libPaths(c(lib, .libPaths()))
suppressPackageStartupMessages(library(mrgsolve))
stopifnot(startsWith(normalizePath(find.package("mrgsolve")), normalizePath(lib)))

ode <- mcode("timing-ode", '
$PARAM CL = 1.1, V = 20, KA = 1.3, KIN = 10, KOUT = 2, IC50 = 2
$CMT GUT CENT RESP
$MAIN RESP_0 = KIN / KOUT;
$ODE
double CP = CENT / V;
dxdt_GUT = -KA * GUT;
dxdt_CENT = KA * GUT - (CL / V) * CENT;
dxdt_RESP = KIN * (1 - CP / (IC50 + CP)) - KOUT * RESP;
', quiet = TRUE)

pk <- mcode("timing-pk", '
$PARAM CL = 1.1, V = 20, KA = 1.3
$PKMODEL cmt = "GUT CENT", depot = TRUE
', quiet = TRUE)

big_data <- expand.ev(ID = 1:500, amt = 100, ii = 12, addl = 49)
big_data <- realize_addl(as.data.frame(big_data))

workloads <- list(
  # many IDs, many observations, ODE
  ode_ids = function() {
    mrgsim(ode, events = ev(amt = 100, ii = 24, addl = 27), nid = 500,
           end = 672, delta = 1, output = "df")
  },
  # one ID, dose every 15 minutes: record handling and LSODA restarts
  dose_dense = function() {
    mrgsim(ode, events = ev(amt = 1, ii = 0.25, addl = 39999), end = 10000,
           delta = 0.25, output = "df")
  },
  # closed form: loop overhead dominates
  pk_ids = function() {
    mrgsim(pk, events = ev(amt = 100, ii = 24, addl = 27), nid = 4000,
           end = 672, delta = 1, output = "df")
  },
  # data set with many dose records, observations only
  data_doses = function() {
    mrgsim(ode, data = big_data, end = 600, delta = 2, obsonly = TRUE,
           output = "df")
  }
)

for(w in names(workloads)) {
  f <- workloads[[w]]
  invisible(f())
  t <- vapply(seq_len(times), function(i) {
    system.time(f(), gcFirst = FALSE)[["elapsed"]] * 1000
  }, 1.0)
  cat(sprintf("%-6s %-11s median %8.1f ms   min %8.1f ms\n",
              label, w, median(t), min(t)))
}
