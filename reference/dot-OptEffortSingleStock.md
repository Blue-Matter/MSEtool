# Optimise fleet effort to match TAC (single-stock)

Calculates fleet-specific effort that achieves target removals (TAC) for
a single-complex (single-stock) model. For multi-complex models this is
still the underlying per-complex solver, called once per complex by
`.SolveEffortByComplex()` from within
[`.OptEffortChoke()`](https://msetool.openmse.com/reference/dot-OptEffortChoke.md).

## Usage

``` r
.OptEffortSingleStock(
  Proj,
  Year,
  TSIndex,
  sim,
  TAC_by_Complex,
  TACType_by_Complex,
  TACUnit_by_Complex,
  MaxFleetEffort = NULL,
  EffortMax = NULL,
  cx = 1L,
  Effort_start = NULL,
  minEffort = 1e-08,
  reltol = 1e-05,
  maxIter = 100,
  max_log_step = log(10),
  maxEffort = 1e+06,
  max_backtrack = 6
)
```

## Arguments

- Proj:

  `hist-class` object containing projected effort and fishery dynamics.

- Year:

  Integer. Current projection year.

- TSIndex:

  Integer. Time-step index of `Year` in `c(YearsHist, YearsProj)`.

- sim:

  Integer. Simulation index.

- TAC_by_Complex:

  Named list of numeric vectors (length `nFleet`), one per complex.
  `NULL` entries indicate no TAC constraint for that complex, in which
  case the effort in `Proj@Effort` at `TSIndex` is returned.

- TACType_by_Complex:

  Character vector (length `nComplex`). `"Removals"` or `"Landings"` for
  each complex.

- MaxFleetEffort:

  Numeric vector (length `nFleet`). Optional per-fleet effort ceiling
  from effort advice; `NA` entries impose no ceiling. Fleets whose
  ceiling is exactly zero are excluded from optimisation.

- EffortMax:

  Numeric vector (length `nFleet`), or `NULL`. Each fleet's
  `Effort@Maximum` at this time step (`.FleetMaximumEffort()`); `NA`
  entries impose no maximum.

- cx:

  Integer. Index of the complex to solve against, within
  `TAC_by_Complex` and the rows of the catch matrix. Default `1`. Values
  other than `1` are used when solving each complex separately to find
  the effort at which it reaches its own TAC.

- Effort_start:

  Numeric vector (length `nFleet`), or `NULL` (default) to start from
  the previous time step's effort. Supplies a warm start when this solve
  is nested inside an outer optimiser that re-solves a nearly identical
  problem each call - see
  [`.OptEffortChoke()`](https://msetool.openmse.com/reference/dot-OptEffortChoke.md).

- minEffort:

  Numeric scalar. Floor substituted for near-zero effort values
  throughout; prevents log-scale arithmetic from collapsing to `-Inf`.
  Default `1e-8`.

- reltol:

  Numeric. Convergence tolerance relative to each fleet's TAC: the solve
  has converged when `|TAC - catch| < reltol * TAC` for every active
  fleet, which does not depend on the units catch is measured in. `NULL`
  uses the default `1e-5`.

- maxIter:

  Integer. Maximum Newton-Raphson iterations before the BFGS fallback is
  attempted. Default `100`.

- max_log_step:

  Numeric scalar. Maximum permitted log-scale step size per fleet per
  Newton-Raphson iteration. Caps multiplicative effort changes at
  `exp(max_log_step)` per iteration, preventing runaway effort when the
  Jacobian is near-singular (e.g. depleted stock). Default `log(10)`
  (i.e. at most a 10× change per iteration).

- maxEffort:

  Numeric scalar. Backstop upper bound on any fleet's effort, used only
  where `.MaxUsefulEffort()` cannot be computed. Default `1e6`.

  ### Effort ceiling.

  Each fleet's ceiling is `.EffortCeiling()`: the lowest of the effort
  at which the fleet alone reaches `maxF` in every area it fishes, its
  `EffortMax`, and its `MaxFleetEffort`. Effort is clamped to the
  ceiling at every step. A fleet that cannot catch its TAC at its
  ceiling fishes at the ceiling; every other fleet still catches its own
  TAC.

  Effort is solved on the log scale so that candidate values are always
  positive. The workflow is:

  1.  **Single active fleet**:
      [`stats::optimize()`](https://rdrr.io/r/stats/optimize.html) over
      the log-scale multiplier, with an automatic bracket search that
      detects whether the TAC is achievable within `maxEffort`.

  2.  **Multiple active fleets**: an informed proportional rescale of
      the starting effort (see below), then diagonal Newton-Raphson with
      a full-Jacobian fallback, each step protected by a backtracking
      line search (see below). Effort values are clamped to
      `[minEffort, maxEffort]` throughout to prevent divergence when
      biomass is low.

  3.  **[`stats::optim()`](https://rdrr.io/r/stats/optim.html) (BFGS)
      fallback**: attempted whenever Newton-Raphson does not converge,
      unless the reason is a genuine effort ceiling (see "Saturation vs.
      stall" below). A solver stall is not evidence the TAC is
      unreachable, so it always gets a further, less-local search before
      the solve is given up on. Effort is bounded by the fleet ceilings,
      and the BFGS solution is kept only if it reduces the squared
      residual of the Newton-Raphson solution.

  ### Fleets that cannot reach their TAC.

  With multiple active fleets, each fleet's catch is first calculated at
  its own ceiling with the other TAC fleets at minimum effort, the most
  catch it can take. A fleet still short of its TAC there starts frozen
  at its ceiling; if every fleet is short, all are returned at their
  ceiling as saturated, without iterating. The remaining fleets are
  solved with the frozen ones fixed (Newton-Raphson, then BFGS over the
  free fleets only). A frozen fleet that then catches more than its TAC
  is released and the free fleets are solved again, at most once per
  fleet.

  ### Warm-start rescale.

  The Newton-Raphson loop starts from the previous time step's effort
  (`Effort_start`, or `Proj@Effort[sim, TSIndex - 1L, ]`).

  ### Backtracking line search

  Each Newton-Raphson step (diagonal or full Jacobian) is accepted only
  if it does not increase the total squared residual across active
  fleets.

  ### Saturation vs. stall

  Two distinct situations freeze a fleet out of further iteration, and
  are tracked separately:

  - *Ceiling*: either (a) the fleet's effort reaches `99%` of its effort
    ceiling while its TAC residual remains positive, or (b) after
    backtracking fails, the fleet's Jacobian entry is flat (`flat_grad`:
    near-zero derivative with a large residual). Both mean catch has
    genuinely stopped responding to this fleet's effort, ie
    biology-driven saturation.

  - *Stall*: after backtracking fails and no fleet shows a flat
    gradient, the fleet with the largest residual is frozen instead. The
    Jacobian said effort should still matter, but the step search
    couldn't find an improving direction, ie a local solver difficulty,
    not evidence the TAC is unreachable. These fleets still get a global
    BFGS attempt before the solve is reported as failed.

  The `saturated` return value is `TRUE` when every fleet still short of
  its TAC was frozen for a ceiling reason, or when a joint `1%` increase
  in the effort of all TAC fleets adds no catch (e.g. the `maxF` cap
  binds and effort only moves catch between fleets). A stall otherwise
  is reported as `converged = FALSE, saturated = FALSE`, a genuine
  solver failure worth surfacing (see `.LogEffortConvergence()`), as
  distinct from an expected, biomass-driven TAC shortfall.

- max_backtrack:

  Integer. Number of times a rejected Newton-Raphson step is halved (in
  log-effort space) before it is treated as a stall. Default `6` (i.e.
  steps as small as `1/64` of the original are tried).

## Value

A list with:

- `Effort` - numeric vector of length `nFleet` giving optimised effort
  per fleet. Fleets with no TAC (`NA`) keep the effort already set for
  this time step in `Proj@Effort`: their effort advice, else last year's
  effort. A fleet that cannot reach its TAC is at its effort ceiling.

- `converged` - `TRUE` if the solve met `reltol`, `FALSE` if not, `NA`
  if there was no active TAC to solve for.

- `saturated` - `TRUE` if the TAC was unachievable within the effort
  ceiling (see "Saturation vs. stall" above) — `FALSE` for an unresolved
  solver stall, even though `converged` is also `FALSE` in that case.

- `TAC`, `Catch` - numeric vectors (length `nFleet`, `NA` outside
  `pos_idx`) giving the target and achieved catch at the returned
  `Effort`.

- `AtCeiling` - logical vector (length `nFleet`), `TRUE` for fleets with
  a TAC whose effort is at their ceiling.

[`.CalcFisheryDynamics()`](https://msetool.openmse.com/reference/dot-CalcFisheryDynamics.md)
overwrites `Hist@Effort` with the effort implied by the F actually
realised, so where the `maxF` cap binds the reported effort corresponds
to the capped F. See that function's `DoBackCalcEffort`.
