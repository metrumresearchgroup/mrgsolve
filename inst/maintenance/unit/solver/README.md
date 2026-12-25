# Solver comparison suite

Manual evaluation of the ODE solvers (`lsoda`, `tsit`, `vern`), the matrix
exponential solver (`expm`) and the closed form solution (`$PKMODEL`) against
an lsoda reference. This is not a unit test: `compare-solvers.R` does not match
`test-*.R` and is not run by the unit test runner.

Run from this directory with the package installed:

```
Rscript compare-solvers.R
```

## Files

| File | Purpose |
|---|---|
| `pk2cmt-ode.cpp` | ODE model; used for lsoda, tsit and vern via `solver()` |
| `pk2cmt-expm.cpp` | Same model with `$LINCMT`; solved with `solver = "expm"` |
| `pk2cmt-pkmodel.cpp` | Same model with `$PKMODEL ncmt = 2, depot = TRUE, auc = TRUE` |
| `pbpk-expm.cpp` | 16 compartment PBPK model (modlib `pbpk`) as rate constants for `$LINCMT`; matches the lsoda solution of `pbpk` to ~1e-11; not yet in `compare-solvers.R` |
| `compare-solvers.R` | Builds the scenarios, simulates every configuration, compares to the reference |

## Model conditions (all three models)

- Two compartments with first-order absorption: `EV`, `CENT`, `PERIPH`
- Trailing `AUC` compartment (`dxdt_AUC = CP`); held at its incoming value
  during steady-state advancement (`SS_ADVANCE`) in the ODE and expm models,
  matching the closed form behavior
- Covariate on clearance: `CL = TVCL * (WT/70)^0.75`; `WT` is a data column
- Captured: `CP` (`CENT/V2`) and `CL`
- Modeled dosing features for the `EV` (oral) and `CENT` (IV) compartments,
  all off by default and set from data columns of the same name:

  | Parameter | Sets | Default |
  |---|---|---|
  | `F1`, `F2` | `F_EV`, `F_CENT` (bioavailability) | 1 |
  | `ALAG1`, `ALAG2` | `ALAG_EV`, `ALAG_CENT` (lag time) | 0 |
  | `DUR2` | `D_CENT = DUR2 * WT/70` (used when `rate = -2`) | 0 |
  | `RATE2` | `R_CENT = RATE2 * WT/70` (used when `rate = -1`) | 0 |

  Duration and rate scale with `WT` so the individuals differ.

Naming: `pk<n>cmt-<method>.cpp`.

## Data conditions (`compare-solvers.R`)

- 3 individuals with `WT` = 50, 70, 100 (so each has a different `CL`)
- Every individual gets the same event records in each scenario
- Output grid: `end = 96`, `delta = 1`, plus extra times 0.25, 6.5, 13.1, 29.9, 40.05

## Scenarios

| Scenario | Condition covered |
|---|---|
| `bolus-multi` | IV bolus into `CENT`, `ii = 12`, `addl = 3` |
| `infusion-multi` | Infusion into `CENT` (4 h), multiple doses |
| `oral-multi` | Oral dose into `EV`, multiple doses |
| `oral-periph` | Dose into `PERIPH`, multiple doses |
| `mixed-routes` | Oral, bolus and infusion at different times, then repeated oral doses |
| `overlap-infusions` | Overlapping infusions into `CENT` plus an oral dose while infusing |
| `ss1-bolus` | Steady state (`ss = 1`), bolus |
| `ss1-oral` | Steady state, oral |
| `ss1-infusion` | Steady state, infusion shorter than `ii` |
| `ss1-infusion-long` | Steady state, infusion longer than `ii` (16 h in `ii = 12`) |
| `ss1-oral-addl` | Steady state dose followed by `addl` doses |
| `ss2-oral` | `ss = 2` (steady state added to existing state) |
| `ss1-zero-order` | Zero-order steady state (`amt = 0`, `rate = 100`, `ss = 1`) into `CENT` |
| `ss1-zero-order-oral` | Same, into `EV` |
| `ss1-zero-order-ii` | Same with `ii = 12` (should not change the result) |
| `ss1-zero-order-then-doses` | Zero-order steady state, then a bolus and oral doses while the infusion continues |
| `ss1-zero-order-after-doses` | Zero-order steady state after earlier doses (replaces the state) |
| `ss1-zero-order-F` | Same with `F_CENT` = 0.6 (no effect expected because `amt = 0`) |
| `ss1-zero-order-reset` | Zero-order steady state, `evid = 3` reset, then a bolus |
| `ss1-then-ss1` | Two steady state doses (different cmt, amt, `ii`) in sequence |
| `reset-evid3` | `evid = 3` reset (all compartments, including `AUC`), then a new dose |
| `reset-evid4` | `evid = 4` reset and dose in one record |
| `reset-then-ss` | `evid = 4` reset combined with a steady state dose |
| `reset-infusion` | Reset during an infusion, then new infusions |
| `auc-off-on` | `AUC` turned off (`evid = 2`, `cmt = -4`) then on again while dosing continues |
| `auc-ss-bolus` | `AUC` with two steady state bolus doses |

Modeled F, ALAG, D and R:

| Scenario | Condition covered |
|---|---|
| `F-oral-multi` | `F_EV` = 0.7, oral multiple doses |
| `F-bolus-multi` | `F_CENT` = 0.6, bolus multiple doses |
| `F-infusion-multi` | `F_CENT` = 0.6 with an infusion (F shortens the infusion duration) |
| `F-ss-oral` | `F_EV` = 0.7, steady state |
| `F-ss-infusion` | `F_CENT` = 1.4 (> 1), steady state infusion |
| `F-oral-ss2` | `F_EV` = 0.7 with `ss = 2` |
| `ALAG-oral-multi` | `ALAG_EV` = 1.5, oral multiple doses |
| `ALAG-bolus-multi` | `ALAG_CENT` = 2, bolus multiple doses |
| `ALAG-infusion-multi` | `ALAG_CENT` = 2, infusion multiple doses |
| `ALAG-ss-oral` | Lag with steady state oral |
| `ALAG-ss-bolus` | Lag with steady state bolus |
| `ALAG-ss-infusion` | Lag with steady state infusion |
| `D-infusion-multi` | Modeled duration (`rate = -2`), multiple doses |
| `R-infusion-multi` | Modeled rate (`rate = -1`), multiple doses |
| `D-ss-infusion` | Modeled duration, steady state |
| `R-ss-infusion` | Modeled rate, steady state |
| `D-ss-infusion-long` | Modeled duration (16 h) longer than `ii` (12 h), steady state |
| `F-ALAG-D-multi` | F, lag and modeled duration together; oral and IV doses |
| `F-ALAG-R-ss` | F, lag and modeled rate with steady state |
| `F-ALAG-reset-evid3` | F, lag and modeled duration with an `evid = 3` reset |
| `F-ALAG-reset-evid4` | F, lag and modeled rate with an `evid = 4` reset and dose |

Several doses at the same time (records with the same time keep their order in the data):

| Scenario | Condition covered |
|---|---|
| `simul-oral-bolus` | Oral and bolus doses at time 0, multiple doses |
| `simul-three-cmt` | Doses into `EV`, `CENT` and `PERIPH` at time 0 |
| `simul-bolus-infusion` | Bolus and infusion into `CENT` plus an infusion into `EV` at the same time |
| `simul-ss1-then-bolus` | Steady state oral dose, then a bolus at the same time |
| `simul-bolus-then-ss1` | Bolus, then a steady state dose at the same time (the steady state replaces the state) |
| `simul-ss1-then-infusion` | Steady state oral dose, then multiple infusions at the same time |
| `simul-ss1-ss1` | Two `ss = 1` doses into different compartments |
| `simul-ss1-ss2` | `ss = 1` dose followed by `ss = 2` dose |
| `simul-ss1-infusion-ss1-oral` | `ss = 1` infusion then `ss = 1` oral dose |
| `simul-late-ss1-bolus` | Steady state and non-steady-state doses at the same time, after earlier doses |
| `simul-F-ALAG-D` | Simultaneous oral and modeled-duration doses with F and lag |
| `simul-F-ALAG-ss` | Steady state oral dose and modeled-duration infusion at the same time, with F and lag |

Stiff models and large time steps. The stiff scenarios override `KA = 500`,
`Q = 2000` and `TVCL = 0.05` with data columns (rate constants 500, 100 and 200
against an elimination rate of 0.0025). The explicit solvers (`tsit`, `vern`,
`tsit-tight`, `vern-tight`) are not meant for stiff models and are skipped on
the `stiff-` scenarios (shown as `-`, not scored).

| Scenario | Condition covered |
|---|---|
| `stiff-oral-multi`, `stiff-bolus-multi`, `stiff-infusion-multi` | Stiff parameters, multiple doses into `EV` or `CENT` |
| `stiff-ss-oral`, `stiff-ss-infusion` | Stiff parameters, steady state |
| `stiff-mixed-routes` | Stiff parameters, oral, bolus and infusion at different times |
| `big-steps-bolus`, `big-steps-oral` | Extra observations at 1e3 and 1e4 time units, multiple doses |
| `big-steps-slow` | Same with slow elimination (`TVCL = 0.001`, `Q = 0.5`) so the state is still nonzero |
| `big-steps-infusion-long` | Infusion of 5000 time units that ends inside a large step |
| `big-steps-ss` | Steady state, then large steps |
| `big-gap-doses`, `big-gap-slow` | Doses 1e3 to 1e4 time units apart |
| `huge-steps-bolus`, `-slow`, `-infusion-long`, `-stiff` | Extra observations at 1e5 and 1e6 time units |

The `huge-` scenarios also skip `tsit`, `vern`, `tsit-tight` and `vern-tight`
(shown as `-` and not scored): one step of 1e5 time units needs more than
`maxsteps` (20000) for the explicit solvers. Steps up to 1e4 pass with them
unless the model is stiff.

`ss = 2` with a lag time is an error in mrgsolve, so `F-oral-ss2` has no lag. `ss = 2` with `amt = 0` is also an error, so there is no `ss = 2` zero-order scenario.

`AUC` accumulation is checked in every scenario (it is one of the compared
columns), not only the `auc-*` ones.

## Configurations

| Name | Model | Solver | Tolerance settings | Pass if error below |
|---|---|---|---|---|
| `lsoda-default` | ode | lsoda | defaults (`rtol = atol = 1e-8`) | baseline, not scored |
| `tsit` | ode | tsit | defaults | 1e-7 |
| `vern` | ode | vern | defaults | 1e-7 |
| `tsit-tight` | ode | tsit | `rtol = 1e-10`, `atol = 1e-12` | 1e-10 |
| `vern-tight` | ode | vern | `rtol = 1e-10`, `atol = 1e-12` | 1e-10 |
| `expm` | expm | expm | n/a | 5e-10 |
| `expm_full` | expm | expm_full | n/a | 5e-10 |
| `pkmodel` | pkmodel | closed form | n/a | 1e-10 |

**Expected bad runs.** The `expected_bad` table in `compare-solvers.R` lists
(scenario, config) pairs known to do badly: `tsit`, `vern` and their tight
variants stop with a stiffness error on the `big-steps-*` and `big-gap-*`
scenarios (`tsit-tight` passes `big-steps-infusion-long`, so it is not listed
there). The script runs them, marks them `[x]` in the table, and reports them in
a separate section as confirmed bad. A listed pair that passes is reported as an
unexpected pass and the script exits nonzero, so the list is kept current;
unlisted failures also exit nonzero.

**Reference:** ode model, lsoda, `rtol = 1e-12`, `atol = 1e-14`. The reference
itself is not scored. `lsoda-default` is lsoda at the model's default
tolerances compared to that reference; it shows how far default lsoda is from
the near-exact answer, as a yardstick for the other columns, and is reported
but not counted as pass/fail.

## Comparison

For each scenario and configuration, records are matched to the reference
(same number of rows, same ID and time). The reported value is the largest
over `EV`, `CENT`, `PERIPH`, `AUC` and `CP` of

```
max(abs(x - ref)) / max(abs(ref), 1e-8)
```

with the maximum taken over all records in the column. A different record
count or time grid, or non-finite output, fails the comparison; a solver error
is reported as `E` and the run continues.

## Not covered

- Time-varying covariates
- F, ALAG, D and R for the `PERIPH` and `AUC` compartments, and `ss = 2` with a lag time (not supported)
- Explicit solvers on stiff models (skipped); models stiffer than the stiff scenarios (fastest to slowest rate about 2e5)
- Models with more than 3 PK compartments, nonlinear models (expm and pkmodel
  do not apply)
- Per-column error reporting (the table shows the worst column only)

## Stiff three-compartment IV benchmark

Run `Rscript stiff-bench.R` from this directory with mrgsolve and
microbenchmark installed. The script compiles `stiff-pk.cpp` once and switches
the same model between expm and LSODA. The default fast distribution clearance
is 10 L/h. The script varies QF from 0.5 to 100 L/h at fixed hourly output,
including the original 100 L/h stress case. The reported stiffness ratio
is the fastest decay rate divided by the slowest at nominal clearance.
Run `Rscript stiff-bench.R --grids` to compare 6, 1 and 0.1 hour output
intervals at the default QF. A separate
single-dose run with `ixpr = 1` reports LSODA method switches.

The benchmark gives 2,000 subjects seven daily 100 mg boluses with lognormal
clearance (median 0.5 L/h, log SD 0.25). Rates stay fixed within each subject.
For each scenario it checks the largest absolute difference divided by
the peak magnitude of each output, then times five simulations per solver
in randomized order. Times include data frame output and exclude compilation.
