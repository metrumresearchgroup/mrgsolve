# Timing: modlib pbpk (lsoda) vs pbpk-expm.cpp (matrix exponential)
# 1000 subjects, once daily dosing for a week, delta = 1. Run from this directory.
suppressMessages({library(mrgsolve); library(microbenchmark)})

td <- tempfile(); dir.create(td)
ode <- mread("pbpk", modlib(), soloc = td, quiet = TRUE)
expm <- mread("pbpk-expm", ".", soloc = td, quiet = TRUE)

# BW differs by ID so every subject has its own rate constants
set.seed(1234)
n <- 1000
data <- ev_rep(ev(amt = 100, cmt = "D", ii = 24, addl = 6), ID = seq_len(n))
data$BW <- rep(rlnorm(n, log(70), 0.2), each = nrow(data) / n)
end <- 7 * 24

run <- function(mod) mrgsim(mod, data, end = end, delta = 1, output = "df")

a <- run(ode); b <- run(expm)
cat("rows:", nrow(a), nrow(b), "\n")
cat("max rel diff Cp:", max(abs(a$Cp - b$Cp)) / max(a$Cp), "\n\n")

mb <- microbenchmark(
  lsoda = run(ode),
  expm = run(expm),
  times = 5
)
print(mb)
print(summary(mb, unit = "ms"))
