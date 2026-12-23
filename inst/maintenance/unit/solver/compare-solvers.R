# Compare solvers and features against an lsoda reference.
#
# This is a manual evaluation script, not a unit test (the name does not
# match test-*.R, so it is not picked up by the unit test runner). Run it
# with the package installed:
#
#   Rscript compare-solvers.R
#
# Models (this directory):
# - pk2cmt-ode.cpp:     ODEs; used for lsoda, tsit and vern
# - pk2cmt-expm.cpp:    k2expm plugin; solved with the matrix exponential
# - pk2cmt-pkmodel.cpp: $PKMODEL closed form
#
# All three models have the same compartments (EV, CENT, PERIPH, AUC), the
# same parameters and CL scaled on the WT covariate (WT is 50, 70 and 100 for
# the 3 individuals).
#
# Scenarios cover bolus, infusion, oral absorption, multiple doses, steady
# state, compartment reset and AUC accumulation (including turning the AUC
# compartment off and on).
#
# Reference: the ODE model with lsoda at very tight tolerances. Every other
# configuration is compared to this reference, record by record, and the
# largest difference (scaled by the largest reference value in that column)
# is reported. A configuration passes a scenario when this error is below
# the configuration's tolerance. The lsoda-default configuration (lsoda at the
# model's default tolerances) is a baseline: reported, not scored.

suppressPackageStartupMessages({
  library(mrgsolve)
  library(knitr)
})

options(mrgsolve_mread_quiet = TRUE, width = 200)

# Directory holding this script and the models
script_dir <- function() {
  # source()d
  ofile <- sys.frame(1)$ofile
  if(!is.null(ofile)) return(dirname(normalizePath(ofile)))
  # Rscript
  args <- commandArgs(trailingOnly = FALSE)
  file <- sub("^--file=", "", args[grepl("^--file=", args)])
  if(length(file)) return(dirname(normalizePath(file[1])))
  getwd()
}

dir <- script_dir()
soloc <- file.path(tempdir(), "solver-compare")
dir.create(soloc, showWarnings = FALSE)

load_model <- function(name) {
  mread(name, project = dir, soloc = soloc, quiet = TRUE)
}

models <- list(
  ode = load_model("pk2cmt-ode"),
  expm = load_model("pk2cmt-expm"),
  pkmodel = load_model("pk2cmt-pkmodel")
)

# Individuals: body weight drives CL
wt <- c(50, 70, 100)

# Observation design shared by every scenario and configuration
end <- 72
delta <- 2
add <- c(0.25, 6.5, 13.1, 29.9, 40.05)

# Scenarios -----------------------------------------------------------------

# One dosing / event record; time-invariant for all individuals
rec <- function(time = 0, amt = 0, cmt = 1, evid = 1, rate = 0, ii = 0,
                addl = 0, ss = 0) {
  data.frame(time = time, amt = amt, cmt = cmt, evid = evid, rate = rate,
             ii = ii, addl = addl, ss = ss)
}

scenarios <- list(
  # dose into each compartment, multiple doses
  "bolus-multi"    = rec(amt = 100, cmt = 2, ii = 12, addl = 3),
  "infusion-multi" = rec(amt = 100, cmt = 2, rate = 25, ii = 12, addl = 3),
  "oral-multi"     = rec(amt = 100, cmt = 1, ii = 12, addl = 3),
  "oral-periph"    = rec(amt = 100, cmt = 3, ii = 12, addl = 3),

  # different routes at different times
  "mixed-routes" = rbind(
    rec(time = 0,  amt = 100, cmt = 1),
    rec(time = 6,  amt = 50,  cmt = 2),
    rec(time = 18, amt = 80,  cmt = 2, rate = 10),
    rec(time = 30, amt = 100, cmt = 1, ii = 8, addl = 2)
  ),

  # infusion overlapping an oral dose and an infusion into the same cmt
  "overlap-infusions" = rbind(
    rec(time = 0, amt = 200, cmt = 2, rate = 20),
    rec(time = 4, amt = 100, cmt = 2, rate = 50),
    rec(time = 5, amt = 100, cmt = 1)
  ),

  # steady state
  "ss1-bolus"    = rec(amt = 100, cmt = 2, ii = 12, ss = 1),
  "ss1-oral"     = rec(amt = 100, cmt = 1, ii = 12, ss = 1),
  "ss1-infusion" = rec(amt = 100, cmt = 2, rate = 25, ii = 12, ss = 1),
  # infusion longer than the interval: 400 / 25 = 16 > 12
  "ss1-infusion-long" = rec(amt = 400, cmt = 2, rate = 25, ii = 12, ss = 1),
  "ss1-oral-addl"  = rec(amt = 100, cmt = 1, ii = 12, ss = 1, addl = 3),
  # ss = 2 adds to the existing state
  "ss2-oral" = rbind(
    rec(time = 0, amt = 100, cmt = 1),
    rec(time = 6, amt = 100, cmt = 1, ii = 12, ss = 2)
  ),
  "ss1-then-ss1" = rbind(
    rec(time = 0,  amt = 100, cmt = 2, ii = 12, ss = 1),
    rec(time = 24, amt = 200, cmt = 1, ii = 24, ss = 1)
  ),

  # compartment reset
  # evid 3 resets all compartments (including AUC); evid 4 resets and doses
  "reset-evid3" = rbind(
    rec(time = 0,  amt = 100, cmt = 1, ii = 12, addl = 5),
    rec(time = 30, evid = 3, cmt = 1),
    rec(time = 40, amt = 100, cmt = 2)
  ),
  "reset-evid4" = rbind(
    rec(time = 0,  amt = 100, cmt = 1, ii = 12, addl = 5),
    rec(time = 30, amt = 50, cmt = 2, evid = 4),
    rec(time = 50, amt = 100, cmt = 1, rate = 0)
  ),
  "reset-then-ss" = rbind(
    rec(time = 0,  amt = 100, cmt = 1, ii = 12, addl = 2),
    rec(time = 30, amt = 100, cmt = 1, ii = 12, ss = 1, evid = 4)
  ),
  "reset-infusion" = rbind(
    rec(time = 0,  amt = 300, cmt = 2, rate = 20),
    rec(time = 6,  evid = 3, cmt = 1),
    rec(time = 10, amt = 100, cmt = 2, rate = 25, ii = 12, addl = 2)
  ),

  # AUC compartment turned off (evid 2, negative cmt) and on again
  "auc-off-on" = rbind(
    rec(time = 0,  amt = 100, cmt = 1, ii = 12, addl = 5),
    rec(time = 14, evid = 2, cmt = -4),
    rec(time = 40, evid = 2, cmt = 4)
  ),
  # AUC with a steady state dose after the compartment is on
  "auc-ss-bolus" = rbind(
    rec(time = 0,  amt = 100, cmt = 2, ii = 12, ss = 1),
    rec(time = 24, amt = 100, cmt = 2, ii = 12, ss = 1)
  )
)

# Build the data set: all individuals get the same events and differ by WT
make_data <- function(events) {
  do.call(rbind, lapply(seq_along(wt), function(i) {
    cbind(ID = i, events, WT = wt[i])
  }))
}

# Configurations -------------------------------------------------------------

# tol: largest allowed scaled difference from the reference; NA = baseline,
#   reported but not scored
# rtol/atol: set on the model when not NULL
configs <- list(
  # lsoda-default is a baseline (default tolerances vs the tight reference);
  # it is reported but not scored (tol = NA)
  list(name = "lsoda-default", model = "ode",   solver = "lsoda", tol = NA),
  list(name = "tsit",        model = "ode",     solver = "tsit",  tol = 1e-7),
  list(name = "vern",        model = "ode",     solver = "vern",  tol = 1e-7),
  list(name = "tsit-tight",  model = "ode",     solver = "tsit",  tol = 1e-10,
       rtol = 1e-10, atol = 1e-12),
  list(name = "vern-tight",  model = "ode",     solver = "vern",  tol = 1e-10,
       rtol = 1e-10, atol = 1e-12),
  list(name = "expm",        model = "expm",    solver = "expm",  tol = 1e-10),
  list(name = "pkmodel",     model = "pkmodel", solver = NULL,    tol = 1e-10)
)

reference <- list(model = "ode", solver = "lsoda", rtol = 1e-12, atol = 1e-14)

setup_model <- function(cfg) {
  mod <- models[[cfg$model]]
  if(!is.null(cfg$solver)) mod <- solver(mod, cfg$solver)
  if(!is.null(cfg$rtol)) mod <- update(mod, rtol = cfg$rtol, atol = cfg$atol)
  mod
}

simulate <- function(mod, data) {
  as.data.frame(mrgsim_d(mod, data, end = end, delta = delta, add = add))
}

# Largest scaled difference across the columns
cols <- c("EV", "CENT", "PERIPH", "AUC", "CP")

compare <- function(x, ref) {
  if(nrow(x) != nrow(ref) || !isTRUE(all.equal(x$time, ref$time)) ||
     !identical(x$ID, ref$ID)) {
    return(list(err = Inf, col = "records"))
  }
  err <- vapply(cols, function(col) {
    max(abs(x[[col]] - ref[[col]])) / max(abs(ref[[col]]), 1e-8)
  }, numeric(1))
  if(anyNA(err)) return(list(err = Inf, col = "NA/NaN"))
  list(err = max(err), col = names(err)[which.max(err)])
}

# Run -----------------------------------------------------------------------

ref_mod <- setup_model(reference)
cfg_mods <- lapply(configs, setup_model)
names(cfg_mods) <- vapply(configs, `[[`, "", "name")

results <- list()

for(sc in names(scenarios)) {
  data <- make_data(scenarios[[sc]])
  ref <- tryCatch(simulate(ref_mod, data), error = function(e) e)
  if(inherits(ref, "error")) {
    stop("reference failed for scenario '", sc, "': ", conditionMessage(ref))
  }
  for(cfg in configs) {
    out <- tryCatch(simulate(cfg_mods[[cfg$name]], data), error = function(e) e)
    if(inherits(out, "error")) {
      msg <- trimws(strsplit(conditionMessage(out), "\n")[[1]][1])
      res <- list(err = NA_real_, col = paste("error:", msg))
    } else {
      res <- compare(out, ref)
    }
    results[[length(results) + 1]] <- data.frame(
      scenario = sc, config = cfg$name, err = res$err, col = res$col,
      tol = cfg$tol, stringsAsFactors = FALSE
    )
  }
}

results <- do.call(rbind, results)
results$scored <- !is.na(results$tol)
results$pass <- !results$scored | (!is.na(results$err) & results$err <= results$tol)

# Report --------------------------------------------------------------------

cat("\nReference: ", reference$model, " model, lsoda, rtol = ", reference$rtol,
    ", atol = ", reference$atol, "\n", sep = "")
cat("Individuals: ", length(wt), " (WT = ", paste(wt, collapse = ", "),
    "); output end = ", end, ", delta = ", delta, "\n\n", sep = "")

cat("Largest scaled difference from the reference ('*' = above tolerance, ",
    "'E' = error)\n\n", sep = "")

fmt <- function(err, pass) {
  ifelse(is.na(err), "E", paste0(formatC(err, format = "e", digits = 1),
                                 ifelse(pass, "", "*")))
}
results$cell <- fmt(results$err, results$pass)
wide <- reshape(results[, c("scenario", "config", "cell")],
                idvar = "scenario", timevar = "config", direction = "wide")
names(wide) <- sub("^cell\\.", "", names(wide))
wide <- wide[match(names(scenarios), wide$scenario),
             c("scenario", vapply(configs, `[[`, "", "name"))]
rownames(wide) <- NULL
tols <- vapply(configs, `[[`, 1, "tol")
tol_row <- c("(tolerance)", ifelse(is.na(tols), "baseline", 
                                   formatC(tols, format = "e", digits = 0)))
print(knitr::kable(rbind(wide, tol_row), format = "pipe", row.names = FALSE, align = c("l", rep("r", length(configs)))))

bad <- results[!results$pass, ]
cat("\n")
if(nrow(bad)) {
  cat(nrow(bad), "of", sum(results$scored), "scored comparisons failed:\n\n")
  bad$err <- signif(bad$err, 3)
  print(knitr::kable(bad[, c("scenario", "config", "err", "tol", "col")], format = "pipe", row.names = FALSE))
} else {
  cat("All ", sum(results$scored), " scored comparisons passed (", 
      sum(!results$scored), " baseline comparisons not scored).\n", sep = "")
}

invisible(results)
