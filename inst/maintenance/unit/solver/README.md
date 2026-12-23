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
| `pk2cmt-expm.cpp` | Same model with `$PLUGIN k2expm`; solved with `solver = "expm"` |
| `pk2cmt-pkmodel.cpp` | Same model with `$PKMODEL ncmt = 2, depot = TRUE, auc = TRUE` |
| `compare-solvers.R` | Builds the scenarios, simulates every configuration, compares to the reference |

## Model conditions (all three models)

- Two compartments with first-order absorption: `EV`, `CENT`, `PERIPH`
- Trailing `AUC` compartment (`dxdt_AUC = CP`); held at its incoming value
  during steady-state advancement (`SS_ADVANCE`) in the ODE and expm models,
  matching the closed form behavior
- Covariate on clearance: `CL = TVCL * (WT/70)^0.75`; `WT` is a data column
- Captured: `CP` (`CENT/V2`) and `CL`

Naming: `pk<n>cmt-<method>.cpp`.

## Data conditions (`compare-solvers.R`)

- 3 individuals with `WT` = 50, 70, 100 (so each has a different `CL`)
- Every individual gets the same event records in each scenario
- Output grid: `end = 72`, `delta = 2`, plus extra times 0.25, 6.5, 13.1, 29.9, 40.05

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
| `ss1-then-ss1` | Two steady state doses (different cmt, amt, `ii`) in sequence |
| `reset-evid3` | `evid = 3` reset (all compartments, including `AUC`), then a new dose |
| `reset-evid4` | `evid = 4` reset and dose in one record |
| `reset-then-ss` | `evid = 4` reset combined with a steady state dose |
| `reset-infusion` | Reset during an infusion, then new infusions |
| `auc-off-on` | `AUC` turned off (`evid = 2`, `cmt = -4`) then on again while dosing continues |
| `auc-ss-bolus` | `AUC` with two steady state bolus doses |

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
| `expm` | expm | expm | n/a | 1e-10 |
| `pkmodel` | pkmodel | closed form | n/a | 1e-10 |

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

- Time-varying covariates, `ALAG`, `F` (bioavailability), `D`/`R` (duration/rate)
- Stiff models (the models here are non-stiff)
- Models with more than 3 PK compartments, nonlinear models (expm and pkmodel
  do not apply)
- Per-column error reporting (the table shows the worst column only)
