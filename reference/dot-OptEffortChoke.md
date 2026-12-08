# Solve fleet effort and targeting under the choke rule

Solves fleet effort under TAC management in a multi-complex model.

## Usage

``` r
.OptEffortChoke(
  Proj,
  Year,
  TSIndex,
  sim,
  StockNames,
  FleetNames,
  TAC_by_Complex,
  TACType_by_Complex,
  TACUnit_by_Complex,
  Compliance,
  MaxFleetEffort = NULL,
  EffortMax = NULL,
  lambda = NULL,
  n_recent = 5,
  minEffort = 1e-08,
  tol = 1e-06,
  inner_reltol = NULL,
  maxEval = 500
)
```

## Arguments

- Proj:

  A projection object containing effort, targeting history, operating
  model settings, and stock/fleet dimensions.

- Year:

  Integer. The simulation year index passed to
  [`.CalcFisheryDynamics()`](https://msetool.openmse.com/reference/dot-CalcFisheryDynamics.md).

- TSIndex:

  Integer. Time-step index into `Proj` arrays for the current year.
  `TSIndex - 1` is used to initialise the warm start.

- sim:

  Integer. Simulation replicate index.

- StockNames:

  Character vector of stock names.

- FleetNames:

  Character vector of fleet names.

- TAC_by_Complex:

  Named list of per-fleet TAC vectors, `NULL` where a complex has no
  TAC.

- TACType_by_Complex, TACUnit_by_Complex:

  Per-complex `"Removals"`/ `"Landings"` and `"Biomass"`/`"Number"`
  vectors.

- Compliance:

  `[nFleet x nComplex]` matrix from `.ResolveComplianceMatrix()`.

- MaxFleetEffort:

  Numeric vector (length `nFleet`), or `NULL`.

- EffortMax:

  Numeric vector (length `nFleet`), or `NULL`. Each fleet's
  `Effort@Maximum` at this time step; see
  [`.OptEffortSingleStock()`](https://msetool.openmse.com/reference/dot-OptEffortSingleStock.md).

- lambda:

  Numeric matrix `[nFleet x nComplex]`, or a scalar or length-`nFleet`
  vector recycled across complexes, or `NULL` (default `1`). Ridge
  penalty weight controlling resistance to year-to-year targeting
  changes.

- n_recent:

  Integer (default `5`). Number of most-recent historical years examined
  to determine which complexes each fleet actively targets.

- minEffort:

  Numeric (default `1e-8`). Floor applied to fleet effort to avoid
  degenerate zero-effort fleets.

- tol:

  Numeric (default `1e-6`). Convergence tolerance passed to the
  optimiser.

- inner_reltol:

  Numeric, or `NULL` (default). Relative convergence tolerance for the
  per-complex root finds during optimisation, as a fraction of the TAC
  being matched; `NULL` uses `1e-6`.

- maxEval:

  Integer (default `500`). Maximum function evaluations allowed across
  the BFGS and Nelder-Mead phases combined.

## Value

A named list with `Effort`, `Delta` (`[nFleet x nStock]`, the
per-complex solution scaled by each stock's previous share of its
complex weight), `converged`, `saturated`, `TAC`/`Catch` (per complex),
`TACMatrix`/`CatchMatrix` (`[nComplex x nFleet]`), `AtCeiling` (per
fleet), `Unresolved` (per complex), `Binding` (per fleet, the index of
the complex whose TAC sets its effort) and `ActiveComplex`.

## Details

Effort is derived from the targeting mix: for each complex, the effort
at which its catch equals its TAC is found by a bracketed root find
(`.SolveEffortByComplex()`), and those are combined by
`Imp@TAC@Compliance` (`.CombineEffortByCompliance()`). Full compliance
stops a fleet at the first TAC reached.Zero compliance lets it run until
the last TAC is reached.
