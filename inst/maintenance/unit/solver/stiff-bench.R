# Run from inst/maintenance/unit/solver with this branch installed.
suppressPackageStartupMessages(library(mrgsolve))
mod <- mread("stiff-pk", ".", soloc = tempdir(), quiet = TRUE)
stopifnot(solver(mod) == "expm")
ode <- solver(mod, "lsoda")
cat("mrgsolve", as.character(packageVersion("mrgsolve")), R.version$platform,
    "LSODA rtol", ode@rtol, "atol", ode@atol, "\n")

set.seed(1429)
n <- 2000L
d <- as.data.frame(ev_rep(ev(amt = 100, ii = 24, addl = 6), ID = seq_len(n)))
d$CL <- rlnorm(n, log(0.5), 0.25)
stopifnot(nrow(d) == n)

benchmark_pk <- function(qf, delta = 1) {
  mod <- param(mod, QF = qf)
  ode <- solver(mod, "lsoda")
  # Construct the nominal amount matrix independently from flows and volumes.
  A <- with(as.list(param(mod)), rbind(
    c(-(CL + QF + QS)/VC, QF/VF, QS/VS),
    c(QF/VC, -QF/VF, 0),
    c(QS/VC, 0, -QS/VS)
  ))
  rates <- -eigen(A)$values
  stopifnot(is.numeric(rates), all(rates > 0))
  ratio <- max(rates)/min(rates)
  cat("QF", qf, "Decay rates (/h)", rates, "ratio", ratio, "\n")
  # Show LSODA method switching on one subject outside the timed runs.
  invisible(mrgsim_e(ode, ev(amt = 100), end = 24, delta = 1, ixpr = 1))
  
  run <- function(x) mrgsim_d(x, d, end = 168, delta = delta, output = "df")
  a <- run(mod)
  b <- run(ode)
  stopifnot(identical(a$ID, b$ID), identical(a$time, b$time))
  cols <- c("CENT", "FAST", "SLOW", "CP")
  err <- sapply(cols, function(k) max(abs(a[[k]] - b[[k]])) / max(abs(a[[k]])))
  cat("\ndelta", delta, "rows", nrow(a), "peak-scaled max errors\n")
  print(err)
  stopifnot(all(err < 1e-6))
  rm(a, b)
  invisible(gc())
  mb <- microbenchmark::microbenchmark(expm = run(mod), lsoda = run(ode),
                                       times = 5L, control = list(order = "random"))
  tab <- summary(mb, unit = "ms")
  print(tab[, c("expr", "lq", "median", "uq", "neval")])
  ms <- setNames(tab$median, tab$expr)
  data.frame(QF = qf, ratio, delta, expm_ms = unname(ms["expm"]),
             lsoda_ms = unname(ms["lsoda"]), speedup = unname(ms["lsoda"]/ms["expm"]),
             max_error = max(err))
}

# Compare stiffness at fixed hourly output, or vary output for the default model.
if("--grids" %in% commandArgs(TRUE)) {
  results <- lapply(c(6, 1, 0.1), function(dt) benchmark_pk(param(mod)$QF, dt))
} else {
  results <- lapply(c(0.5, 1, 2, 5, 10, 30, 100), benchmark_pk)
}
print(do.call(rbind, results), row.names = FALSE)
