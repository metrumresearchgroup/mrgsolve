# Write reference output for tests/testthat/test-devtran-equivalence.R
#
# Run from the package root against the build you want to treat as the
# reference (normally: before changing DEVTRAN):
#
#   Rscript inst/maintenance/devtran-reference.R
#
# The scenarios live in tests/testthat/helper-devtran-scenarios.R.

library(mrgsolve)

source("tests/testthat/helper-devtran-scenarios.R")

mod <- devtran_scenario_model()
sc <- devtran_scenarios()
ref <- lapply(sc, devtran_scenario_run, mod = mod)

file <- "tests/testthat/ref/devtran-equivalence.rds"
dir.create(dirname(file), showWarnings = FALSE)
saveRDS(ref, file, version = 2)

message("wrote ", length(ref), " scenarios to ", file)
