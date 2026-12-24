library(mrgsolve)

pk2 <- modlib("pk2", quiet = TRUE)
pk2lin <- modlib("pk2lin", quiet = TRUE)
models <- list(pk2 = pk2, expm = pk2lin, expm_full = solver(pk2lin, "expm_full"))

set.seed(309)
first <- sample(1:31, 24, replace = TRUE) / 16
grids <- list(hourly = 0:48, irregular = c(0, cumsum(as.vector(rbind(first, 2 - first)))))
# Each solver occupies each timing position equally often.
orders <- rbind(c(1, 2, 3), c(2, 3, 1), c(3, 1, 2),
                c(3, 2, 1), c(2, 1, 3), c(1, 3, 2))
for(grid in names(grids)) {
  times <- grids[[grid]]
  obs <- data.frame(ID = rep(1:2000, each = length(times)), time = times,
                    evid = as.integer(times == 0), amt = 100 * (times == 0), cmt = 1)
  simulate <- function(mod) mrgsim_d(mod, obs, output = "matrix")
  warm <- lapply(models, simulate)
  shared <- c("EV", "CENT", "PERIPH", "CP")
  errors <- lapply(warm, function(out) {
    stopifnot(identical(out[, c("ID", "time")], warm$pk2[, c("ID", "time")]))
    apply(abs(out[, shared] - warm$pk2[, shared]), 2, max)
  })
  elapsed <- matrix(NA_real_, nrow(orders), length(models))
  for(run in seq_len(nrow(orders))) {
    for(i in orders[run, ]) {
      # Batch simulations to reduce the effect of clock resolution.
      gc()
      elapsed[run, i] <- system.time(for(j in 1:5) simulate(models[[i]]))[["elapsed"]] / 5
    }
  }
  print(data.frame(grid, model = names(models), ms = 1000 * apply(elapsed, 2, median),
                   max_abs_error = do.call(rbind, errors)), row.names = FALSE)
}

# Only A and B feed B, so the analytical B trajectory is independent of D.
tail_model <- mcode("pk2bench_tail", '
$PARAM K12=.024, K13=.81, K10=1.36, K21=.023, K23=.56, K24=.002, K20=1.17,
       K34=.01, K30=2.54, K43=1.03
$CMT A B C D
$LINCMT
', quiet = TRUE)
obs <- data.frame(ID = 1, time = c(0, 0.01, 0.03, 0.1, 7, 10.5))
p <- as.list(param(tail_model))
ref <- with(p, {
  a <- K12 + K13 + K10
  b <- K21 + K23 + K24 + K20
  h <- sqrt(((a - b) / 2)^2 + K12 * K21)
  t <- tail(obs$time, 1)
  36 * exp(-(a + b) * t / 2) * (cosh(h * t) + (a - b) / (2 * h) * sinh(h * t))
})
for(method in c("expm", "expm_full")) {
  mod <- solver(tail_model, method)
  D0 <- c(0, 3e10, 3e12, 3e14)
  B <- vapply(D0, function(d) {
    tail(mrgsim_df(mod, obs, init = list(B = 36, D = d))$B, 1)
  }, numeric(1))
  print(data.frame(method, D0, B, reference = ref, rel_error = abs(B / ref - 1)),
        row.names = FALSE)
}
