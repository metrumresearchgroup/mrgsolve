# Stiffness assessment: `stiffness()`

Give users a way to ask "is my model stiff, when, and which compartments are
responsible?" without having to know anything about Jacobians or eigenvalues.

## Single individual only (2026-12-05)

To keep the first version simple, `stiffness()` and `ode_jacobian()` work on
a single individual with no variability:

- `stiffness(x, events = NULL, ..., times, horizon, zero_tol, pert)`: dosing
  only through an `ev` object; `data`, `idata`, and `nid` are errors, as is
  an `ev` with more than one `ID`. The model is simulated with `zero_re()`
  and parameters come from the model (`param()`). No `ID` column in the
  output; `summary()` returns `overall` (one row) instead of `by_id`.
- `ODE_STIFFNESS(funs, mod, time, y, pert, floor, zero_tol)`: no per-row
  parameters or ETAs, `$MAIN` initial conditions evaluated once at the first
  row.
- `ode_jacobian()` lost its `eta` argument; ETAs are always zero.
- `tol_check()` output lost its `ID` column.

The population version (per-row parameters carried from `data` / `idata`,
ETAs from data via `etasrc`, `by_id` summary) worked and was tested; it is in
commit 5c2798c1 and can come back if needed. Sections below that mention
`data`, `idata`, `ID`, or per-ID summaries describe that earlier design.

## Revised architecture (2026-12-04): supersedes the two-copy DEVTRAN

The two-copy `DEVTRAN` template (`devtran_impl<bool>` / `STIFFTRAN`) below is
**not being pursued**. Instead, three pieces, none of which adds per-record
work to `mrgsim()`:

1. **Batch Jacobian outside `DEVTRAN`.** A C++ entry point that takes the
   matrix of states and times from an ordinary simulation, builds the
   `odeproblem` once, and returns per-row system summaries and (optionally)
   per-compartment summaries computed with Armadillo. Reuses the
   `ode_jacobian()` kernel. Adds `growth = max(Re λ)` (positive = a growing
   mode) alongside the `|Re λ|` measures.
2. **`self.solver()` in model code (pull, not push).** `databox` gains a
   solver pointer and a query function pointer (same pattern as
   `mrgsolve::resim`). `DEVTRAN` sets them **once per run** (one line);
   nothing happens per record unless model code calls `self.solver()`,
   typically in `$TABLE`. Returns a `mrgsolve::solverstats` struct read from
   LSODA via new getters: `nst`, `nfe`, `nje`, `meth` (1 Adams / 2 BDF),
   `tsw`, `h` (last step), `lambda_est` (`pdlast` or `pdnorm`), `hlambda`,
   and `limiting_cmt` = argmax `|acor[i]| * ewt[i]` (the compartment with the
   largest weighted local error at the last step, i.e. the one limiting the
   step size; `ewt` holds reciprocal weights after setup).
3. **`stiffness()` in R.** Runs the simulation (all compartments, no
   rounding), recovers per-row parameters / ETAs, calls the batch entry, and
   joins with solver stats when the model captures them. Summary aimed at
   "when does it get into trouble" (intervals with the most solver work,
   highest index, any growth) and "who" (fast / limiting compartments).

The sections below are kept for background (metric, participation, output
design, assessment times); where they describe `STIFFTRAN` or
`devtran_impl`, read them as superseded.

## Hard constraint: zero cost unless `stiffness()` is called

None of this machinery may run, or even be checked for, during an ordinary
`mrgsim()` call. That means:

- no new per-record or per-step branches in the `DEVTRAN` loop or in `LSODA`
- no extra counters collected, no extra memory allocated, no extra columns
- no new arguments that `mrgsim()` has to process

The design below gets there by compiling the simulation loop twice (once with
the stiffness work compiled in, once without) and choosing which one to call
from R. The ordinary path is the `false` instantiation, where the stiffness
blocks are dead code that the compiler removes.

## Background: what we are measuring

Stiffness is a property of the whole ODE system at a particular time and
state, not of a single compartment. It comes from the eigenvalues λ of the
Jacobian J = ∂f/∂y evaluated at (t, y(t)). Each eigenvalue is a mode; a fast,
strongly decaying mode (large negative Re λ) alongside the slower dynamics we
actually care about is what makes explicit methods take tiny steps.

Consequences for the design:

- **Per-compartment stiffness is not well defined.** Modes generally involve
  several compartments. What we *can* report is how much each compartment
  participates in the fastest mode(s), via participation factors
  p_ik = |w_ik · v_ik| (left eigenvector w, right eigenvector v, normalized
  so the p_ik for each mode sum to 1). This answers "which compartments make
  it stiff" without the user choosing one up front.
- **One time point is not enough for nonlinear models.** Linear PK has a
  constant J, so one evaluation suffices. TMDD, Michaelis-Menten, PD feedback,
  and fast transit chains have state-dependent J; they can be stiff right
  after a dose and benign at trough, or the other way round. So we assess at
  many times, and a single time is just a special case.

## Two kinds of evidence, both only inside `stiffness()`

### 1. What the solver experienced (cheap)

LSODA already switches between Adams (non-stiff) and BDF (stiff) as it detects
stiffness, and it already keeps the bookkeeping: `nst` (steps), `nfe`
(function evaluations), `nje` (Jacobian evaluations), `mused` (method in use),
`tsw` (time of last switch). These are private members in `src/LSODA.h`
today.

- Add `const` getters for those fields. Getters that are never called cost
  nothing, so this does not touch the ordinary path.
- The counters are reset whenever LSODA is reinitialized (`istate = 1`: every
  dose that calls `prob.lsoda_init()`, and every new ID; see the reset block
  in `LSODA::lsoda` around `nst = 0; nje = 0; mused = 0;`). So in the
  stiffness instantiation we read them after every `prob.advance()` and keep
  per-interval deltas (prior value treated as 0 when `Istate` was 1 going in).
- **Do not add per-step tallies inside `stoda()`.** A true "fraction of steps
  taken with BDF" would need a counter in the inner step loop, which would
  cost every simulation. Use proxies that LSODA already maintains:
  `nje > 0` in an interval means BDF was used in that interval, `mused` at the
  end of the interval, and `tsw`.

**LSODA's own eigenvalue estimate.** LSODA's method switch already keeps a
running estimate of the dominant eigenvalue magnitude
(`src/lsoda_functions.h`):

- In Adams mode, `pdlast` is the most recent Lipschitz-constant estimate,
  computed from the corrector convergence rate
  (`pdest = max(pdest, rate / fabs(h_ * el[1]))`).
- In BDF mode, `pdnorm` is the weighted norm of the Jacobian LSODA is
  already using.
- `methodswitch()` decides on `pdh = |h| * pdlast` (or `* pdnorm`).

This is the same idea as DifferentialEquations.jl's `AutoSwitch` check
(`stiffness = |eigen_est * dt| / alg_stability_size(alg)`): a cheap,
approximate λ_max that falls out of the integration for free. Add getters for
`pdlast`, `pdnorm`, and `h_`, and report `lambda_est` (`pdlast` or `pdnorm`,
whichever matches `mused`) and `hlambda` (`|h| * lambda_est`) at each
assessment row.

This fits the goal: a cheap heuristic that helps the user understand the
system, not rigorous ODE analysis. Caveats to document:

- `pdlast` and `pdest` are reset when LSODA reinitializes (every dose that
  calls `lsoda_init()`, and every new ID). A row immediately after a dose may
  have little or no estimate (`lambda_est = 0` or `NA`).
- The estimate reflects the most recent steps before the row, not the whole
  interval. A transient fast mode between two output times can be missed;
  a denser output grid in the `stiffness()` call is the remedy.

This evidence is reported, but it is not the main result. It depends on
tolerances and on LSODA's switching heuristics, and it is most useful as a
cross-check against the eigenvalue analysis.

### 2. Eigen-analysis of the Jacobian (the main result)

At each assessment record, after the row has been written to the output:

1. Take the current state `Y` and time `tto`.
2. Build J by forward differences on `odeproblem::call_derivs()` (this already
   includes infusion rates `R0` and the compartment on/off mask). Perturb each
   state by `δ_j = sqrt(eps) * max(|y_j|, atol_j / rtol_j)`, following the
   same scaling `LSODA::prja` uses, so compartments at exactly 0 are handled.
   Cost: `neq + 1` calls to the model's `$ODE` function per assessment.
3. **Restore the model state.** `$ODE` code can assign to variables that are
   also captured or used later. Finish with `prob.init_derivs(tto)` so the last
   call to `$ODE` is at the unperturbed state, which is what `advance()` leaves
   behind today. Doing the Jacobian *after* the output row is written means
   captured values in that row are never affected.
4. Eigen-decompose with `arma::eig_gen` (RcppArmadillo is already in
   `LinkingTo`; no new dependency). Left eigenvectors come from
   `eig_gen(J.t())` or from inverting the right-eigenvector matrix; for the
   small `neq` typical of PK models, inverting is fine.
5. Store a fixed-width summary per assessment row (see Output below).

### Metric

The classic stiffness ratio max|Re λ| / min|Re λ| is a poor headline number
for PK models. An empty depot, a compartment that's switched off, or a
conserved quantity gives an eigenvalue near 0 and the ratio blows up for no
meaningful reason. The headline metric is instead

    stiffness index S = max|Re λ| × T

where T is the time span the user cares about (default: the dosing interval
if one can be inferred, otherwise the simulation end time; user can override
with `horizon =`). S is "how many of the fastest time constants fit in the
window". Large S (rule of thumb > ~1e3) means an explicit solver would need
many more steps than the dynamics of interest require.

The ratio is still reported as secondary information, with eigenvalues where
|Re λ| < `zero_tol` excluded from the denominator.

## Implementation

### C++: one loop, two instantiations

Turn the body of `DEVTRAN` into a function template:

```cpp
template <bool Stiff>
Rcpp::List devtran_impl(const Rcpp::List parin, const Rcpp::List& funs,
                        const Rcpp::NumericMatrix& inpar,
                        const Rcpp::NumericMatrix& inidata,
                        Rcpp::S4& mod);

// [[Rcpp::export]]
Rcpp::List DEVTRAN(...)   { return devtran_impl<false>(...); }

// [[Rcpp::export]]
Rcpp::List STIFFTRAN(...) { return devtran_impl<true>(...); }
```

Inside the loop, the stiffness work goes in `if(Stiff) { ... }` blocks. `Stiff`
is a compile-time constant, so every compiler removes those blocks from the
`false` instantiation at `-O2` without needing C++17 `if constexpr` (this
matters for the R 4.1.3 CI job). There are three hook points:

- around `prob.advance(tfrom, tto, solver)`: read LSODA counters before and
  after
- after the output row is written: Jacobian, eigen-analysis, state restore,
  store the summary row
- at the end: add the stiffness matrix to the returned list

Allocation of the stiffness result matrix also goes inside `if(Stiff)`.

**Cost to the ordinary path.** `DEVTRAN` becomes a one-line forwarding
function to `devtran_impl<false>`. The forwarding call happens once per
simulation, not per record. Binary size grows by roughly one extra copy of the
loop (DEVTRAN is ~24-29 KB of `__text` today). Both need to be verified (see
Verification).

**Work directly on the current `DEVTRAN`.** The earlier `devtran-object` /
`hack-devtran` restructuring branches are stale and are not a prerequisite
(if that refactor is pursued again it starts over). Keep the stiffness hooks
small and self-contained inside `src/devtran.cpp` so that any later
restructuring can lift them as-is:

- Each hook is a short `if(Stiff) { ... }` block that calls a free function
  (e.g. `stiff_record(...)`) defined alongside `ode_jacobian()`, rather than
  inline logic in the loop body.
- The only loop state the hooks touch is `prob`, `solver`, `tfrom`, `tto`,
  `this_rec`, `id`, and the stiffness result buffer.

### R: `stiffness()`

```r
stiffness(x, data = NULL, idata = NULL, events = NULL, ...,
          times = NULL, horizon = NULL, zero_tol = 1e-8,
          by_cmt = FALSE, jacobian = FALSE)
```

- It accepts the same inputs as `mrgsim()` and goes through the same data
  preparation in `do_mrgsim()`, so recsort, tgrid, carry_out, etc. all behave
  identically.
- Entry point selection: `do_mrgsim()` currently names the symbol in its
  `.Call(`_mrgsolve_DEVTRAN`, ...)`. Make that symbol an internal argument
  whose default is `_mrgsolve_DEVTRAN`. `stiffness()` passes
  `_mrgsolve_STIFFTRAN`. That replaces a constant with a variable at one call
  site; it adds no logic to the ordinary path.
- The extra `stiff` element in the returned list needs to get back to
  `stiffness()`. `do_mrgsim()` builds the `mrgsims` object from `out` and would
  otherwise drop it. Options, in order of preference:
  1. Have `stiffness()` call a small shared helper that does the `.Call` and
     returns `out` unchanged, with `do_mrgsim()` refactored to call the same
     helper. That requires no branching on the ordinary path.
  2. Attach `out$stiff` as an attribute in `do_mrgsim()` if it's non-NULL.
     That's one R-level `is.null()` per `mrgsim()` call. It's negligible, but
     it does break the spirit of the constraint, so it's the fallback only.
- **Errors early** for models with no ODEs (`neq == 0`) and for closed-form
  models (`advan` 1-4, 11, 12). Stiffness doesn't apply to them.

### When to assess

Two modes, same mechanism:

- **Every simulated time.** Default: every output (observation) record, i.e.
  every row `mrgsim()` would return. Users already control these with
  `tgrid` / `delta` / `end`, `obsonly`, or the observation rows in their data,
  so no new data convention is needed. For finer resolution, pass a denser
  grid to the `stiffness()` call only.
- **Specific times in a specific regimen.** `times =` restricts assessment to
  those times. The simulation still runs from time 0, because the state at,
  say, week 6 of qd dosing depends on accumulation; only the assessment is
  restricted.

  ```r
  dosing <- ev(amt = 100, ii = 24, addl = 59)
  stiffness(mod, events = dosing, times = 1008)          # day 42
  stiffness(mod, events = dosing, times = 1008 + 0:24)   # one interval at week 6
  ```

  For "at steady state", a steady-state dose (`ss = 1`) avoids the run-up.

Details:

- **`times` are merged into the output grid.** `stiffness()` adds `times` to
  the simulation's output times before the run (R side only; they become
  ordinary observation records), so they don't need to line up with
  `delta`. Assessment then happens only at records whose time is in `times`.
- **Each row summarizes the interval up to it.** There is no per-LSODA-step
  output; that would need a hook in the inner step loop, which breaks the
  zero-cost rule. Resolution is set by the output grid.
- Assessment happens on observation records only, never on dose records, so we
  never evaluate J at the instant of a discontinuity.
- **Doses at the same time as an assessment.** At `times = 1008` with a dose
  at 1008, `recsort` decides whether the observation is processed before the
  dose (trough) or after it (peak). These can differ a lot in nonlinear
  models. Document this and suggest e.g. `1008 + 0.01` for the post-dose
  state.
- The pass-through of an optional data column (e.g. `STIFF = 1` rows) is
  deferred. Revisit if users ask; `times` plus observation records covers the
  cases discussed so far.

### Output

`stiffness()` returns an object of class `stiffness`: a list with

- `system`: one row per assessed record (table below)
- `cmt`: one row per compartment per assessed record, if `by_cmt = TRUE`
  (see "Per-compartment table"); otherwise `NULL`
- `sim`: the simulated output as an `mrgsims` object

`as.data.frame()` returns `system`. The `system` table:

| column | meaning |
|---|---|
| `ID`, `time` | as in `mrgsim()` output |
| `lambda_max` | max \|Re λ\| (fastest decay rate) |
| `lambda_min` | min \|Re λ\| over eigenvalues with \|Re λ\| > `zero_tol` |
| `ratio` | `lambda_max / lambda_min` |
| `index` | `lambda_max * horizon` |
| `osc` | max \|Im λ\| (oscillatory modes; flagged, not part of the index) |
| `fast_cmt` | compartment with the largest participation in the fastest mode |
| `fast_p` | that participation factor |
| `lambda_est` | LSODA's running λ_max estimate (`pdlast` or `pdnorm`) |
| `hlambda` | `abs(h) * lambda_est`, LSODA's own stiffness measure |
| `bdf`, `nst`, `nje` | solver evidence for the interval ending at this record |

Returning `sim` lets the user plot concentration and the stiffness index
together without running the model twice.

#### Per-compartment table (`by_cmt = TRUE`)

A ranking of every state, not just the one in the fastest mode. One row per
compartment per assessed record, ranked fastest first:

| column | meaning |
|---|---|
| `ID`, `time`, `cmt` | identifiers |
| `self_rate` | `-J[k,k]`: how fast compartment k turns over if all other states are held fixed |
| `dom_rate` | `abs(Re λ)` of the mode compartment k participates in most |
| `dom_p` | k's share of that mode (1 = the mode is k by itself) |
| `fast_p` | k's share of the system's fastest mode |
| `rank` | 1 = fastest, by `dom_rate` |

Participation here is normalized per compartment (each row of the
compartment × mode matrix sums to 1), so it reads as "how this compartment's
behavior is spread across the modes". The system table's `fast_p` is
normalized per mode instead.

Rank by `dom_rate`, and show `self_rate` alongside it. They can differ a lot,
and the difference is informative. In the prototype TMDD model (fast binding)
at day 41 of qd dosing:

```
      cmt  self_rate  dom_rate  dom_p  rank
   TARGET    18433     18434    1.00     1
  COMPLEX     1.05      0.05    1.00     2
     CENT     0.088     0.01    1.00     3
```

COMPLEX turns over at `KOFF + KINT = 1.05` in isolation, but binding is so
fast that it just tracks drug and target, and it actually moves at 0.05.
`self_rate` alone would rank it wrong.

Implementation notes:

- Computed in the `<true>` instantiation only, and only when `by_cmt = TRUE`.
  That's a runtime check, but it lives entirely inside the stiffness path, so
  the zero-cost rule is unaffected.
- Needs left eigenvectors: `W = inv(V)` from `arma::eig_gen`, then
  `P[k,i] = abs(W[i,k] * V[k,i])`.
- **Defective Jacobians.** Repeated eigenvalues can make V singular, e.g. a
  model where `KA` equals the elimination rate. Detect with `arma::inv`'s
  return value / `rcond(V)`, and report `NA` for `dom_rate`, `dom_p`, and
  `fast_p` at that row rather than erroring. `self_rate` is always available.
- Size is `neq × records` rows: fine as a long table.

A `plot()` method was built and then removed (2026-12-05); users plot the
`system` / `cmt` tables themselves. It could draw `dom_rate` over time on a log scale, one
line per compartment.

#### Eigenvalue table (2026-12-05)

`by_cmt` was dropped: `cmt` and `eigen` are always returned (same size,
`neq × records` rows each, and already computed in the loop). `eigen` has
one row per eigenvalue: `ID`, `time`, `mode` (1 = largest `|Re|`), `re`,
`im`, `rate = |re|`, and `cmt` / `p` (the compartment with the largest
participation in that mode, normalized within the mode; `NA` when the
eigenvectors are singular). Modes are ordered at each row separately, so a
mode number is not tracked across time.

#### Other output

`jacobian = TRUE` additionally returns J at each assessed record as a
`neq x neq x nrow` array, plus the full participation matrix for the fastest
few modes. This is opt-in because its size is O(neq² × records).

A `summary()` method reports per ID: the max index and the time it occurs,
whether BDF was ever used and from when, the most frequent `fast_cmt`, and,
if `by_cmt = TRUE`, each compartment's typical rank.

## Quick first step: `ode_jacobian()`

**Status: done (uncommitted).** `R/ode_jacobian.R`, `src/jacobian.{h,cpp}`,
`tests/testthat/test-ode-jacobian.R`. The kernel is
`ode_jacobian(odeproblem&, time, y, pert, arma::mat&)`; it makes the
unperturbed `$ODE` call last so variables assigned in `$ODE` end at their
values for `y`. An R prototype of `stiffness()` built on it lives in the
(gitignored) `test.R` for experimenting with the output design.

Before the template work, build a standalone Jacobian function that runs
entirely outside `DEVTRAN`. This gives something usable early and becomes the
kernel the full version calls.

- Model it on `TOUCH_FUNS` (`src/odeproblem.cpp`), which already builds an
  `odeproblem` from the model object, sets ETAs to 0, and runs
  `config_call()` and `init_call()` (so `$MAIN` is evaluated).
- Then call `prob.call_derivs()` at `y` and at `y + δ_j e_j` for each
  compartment and return the `neq x neq` Jacobian.
- Write the finite-difference part as a free function,
  `jacobian(odeproblem&, y, t)`, so the `<true>` loop instantiation can call
  it later.
- The R interface mirrors `rootSolve::jacobian.full()`, including a
  perturbation argument, so deSolve users find it familiar. The R side does
  `eigen()`.

Limitations, compared with the full version: time-varying parameters must be
passed in by hand (update the model with `param()` before calling; the
`param` argument was removed 2026-12-05), infusion rates don't affect J, ETAs are 0 unless passed, and there is
no solver evidence.

Zero-code check available today: `update(mod, ixpr = 1)` makes LSODA print a
message on each method switch (`src/LSODA.cpp`, `methodswitch` handling),
which answers "did LSODA ever think this was stiff?" without timing.

## Prior art

- **deSolve:** `diagnostics()` prints LSODA's `istate` / `rstate` (step and
  evaluation counts, method at last step, time of last switch). Same
  information as our solver-evidence columns.
- **rootSolve:** `jacobian.full(y, func, parms)` + `eigen()` is the
  documented pattern for stability analysis. Model for `ode_jacobian()`.
- **DifferentialEquations.jl:** auto-switching solvers compare
  `|eigen_est * dt| / alg_stability_size(alg)` against `stifftol` /
  `nonstifftol` (default 9/10), switching after `maxstiffstep = 10` /
  `maxnonstiffstep = 3` consecutive detections. Maintainers describe it as a
  deliberately cheap heuristic. Our `lambda_est` / `hlambda` is the LSODA
  analog.

## Implementation order

1. `ode_jacobian()` (standalone, no loop changes). **Done** (2ef2fc96).
2. Equivalence and timing harness for `mrgsim()`. **Done** (bf574940).
   `tests/testthat/test-devtran-equivalence.R` (scenarios in
   `helper-devtran-scenarios.R`, reference in `ref/`, regenerate with
   `inst/maintenance/devtran-reference.R`; `MRGSOLVE_DEVTRAN_EXACT=yes` for
   bit-identical A/B checks) and `inst/maintenance/devtran-timing.R`.
   Base-vs-base noise on this machine: ~1-5% on the median, <2% on the min;
   compare mins. The helper, test, and `ref/` were later untracked (kept
   locally only; recover from bf574940); the maintenance scripts remain.
3. LSODA getters + `solverstats` + `self.solver()`; the one-line `DEVTRAN`
   change. **Done** (c0c0ac3f). Bit-identical against the reference; timing
   mins within 1-2 ms on all four workloads.
4. Batch Jacobian entry point `ODE_STIFFNESS` (system + per-compartment
   summaries, `growth`, ranks computed in C++). **Done.** ~3 us/row; on a
   67k-row run `stiffness()` adds ~0.2 s to a 0.5 s simulation.
5. `stiffness()` in R (class `mrgstiff`), `summary()` /
   `as.data.frame()`, tests. **Done.** Solver stats are picked up from
   `solver_*` captures (see `?stiffness`); `work` = steps since the previous
   record.

## Verification

1. **Ordinary path unchanged.** Build an equivalence harness: 16 scenarios
   (bolus / infusion / SS / reset+obsaug × recsort 1-4, with lag, addl, tad,
   `self.mtime()`). Capture outputs from the build before the template change
   and require `tolerance = 0` after it. Bank it as a repo test with stored
   reference values (the suite asserts literal values inline, e.g.
   `test-recsort.R`; there is no `expect_snapshot` use).
2. **Timing.** Time ~4 workloads (including a dose-dense one), baseline vs.
   new build, alternating rounds.
   Expect deltas in the noise. Compare `DEVTRAN` symbol size before and after.
3. **Analytic Jacobians.**
   - 1-cmt oral: eigenvalues `-ka`, `-CL/V`.
   - 2-cmt IV: closed-form eigenvalues (α, β).
   - Linear model: J constant across time; index varies only with `horizon`.
4. **State-dependent stiffness.** A TMDD house model at a high and a low dose.
   The index should rise with target-complex formation rate and change over
   time.
5. **No side effects.** A model that assigns a variable in `$ODE` and
   captures it: `stiffness()`'s attached simulation output must be identical
   to `mrgsim()` output for the same inputs.
6. **Solver cross-check.** For a model known to be stiff, intervals with large
   index should coincide with `nje > 0`, and `lambda_est` should be the same
   order of magnitude as `lambda_max` away from doses.
7. **Per-compartment table.** `house()`: each compartment is its own mode
   (`dom_p = 1`, `dom_rate == self_rate`: RESP 2, GUT 1.2, CENT 0.05). TMDD:
   COMPLEX has `dom_rate` well below `self_rate`. A defective J (`KA` equal to
   the elimination rate) gives `NA` participation, not an error.
8. **`times` merging.** Off-grid `times` produce assessment rows at exactly
   those times; on-grid `times` don't duplicate rows; assessment rows at a
   dose time follow `recsort`.

## Open questions

- Default `horizon` when there is no dosing interval in the data: simulation
  end time, or the observation spacing (which is what drives step count in
  practice)?
- Should `osc` (complex eigenvalues) be reported more prominently? Oscillating
  PD feedback models are a case where users may misread a stiffness warning.
- Is a threshold-based verdict ("stiff" / "not stiff") helpful, or does it
  invite over-reliance on a rule of thumb? Leaning toward reporting numbers
  plus guidance in the docs.

## Solver statistics at compile time (2026-12-05)

`mread(..., solver = TRUE)` (also `mcode()`, `mread_cache()`, 
`mcode_cache()`) or `$PLUGIN solverstats` adds the `self.solver()` code and 
the eight `solver_*` captures to the model's first `$TABLE` / `$POST` / 
`$ERROR` block (or a new `$TABLE`). Only the first such block is scanned for 
`capture` declarations by `move_global2()`, hence appending there.

- **Separate build directory.** `cleanso()` unloads and deletes every loaded 
  shared object in a model's build directory when the model is rebuilt, so a 
  second build of the same model kills the first. `solver = TRUE` builds 
  under `<soloc>/solverstats/`, so the plain and solver builds coexist; this 
  also gives `mread_cache()` a separate cache file. The plugin-in-file route 
  doesn't need this (the file always has the plugin).
- **Reserved names:** `solver_stats` and the `solver_*` captures; using them 
  in a model built with the plugin is an error.
- **Run-to-run on/off:** keep both model objects; or hide the columns on the 
  solver build with `outvars`.
- **Cost (1000 IDs x 337 records, one-week PK):** plain 174 ms (min); 
  solver build 194 ms with the columns, 182 ms with them hidden by 
  `outvars` (~25 ns/record for the `self.solver()` call). Plain builds are 
  unaffected.
- `stiffness()` informs once per session when no solver columns are present.
