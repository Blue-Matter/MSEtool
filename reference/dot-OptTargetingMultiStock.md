# Estimate stock-specific targeting weights for a fixed fleet effort

`.OptTargetingMultiStock()` is the effort-control counterpart to
[`.OptEffortChoke()`](https://msetool.openmse.com/reference/dot-OptEffortChoke.md).
Under TAC management, effort is derived from the targeting mix by the
choke rule. Under effort management there is no TAC to solve for - fleet
effort is instead fixed by the MP's `Effort` advice - but a fleet
fishing several complexes still has to decide how to point that fixed
effort across them. This function solves for the targeting weights
`delta_{c,f}` (one per fleet-complex pair; the stocks within a complex
keep their relative weights from the previous time step) that maximise a
concave transform of total catch (an interim stand-in for catch *value*,
pending complex-specific bio-economic prices - see Details), subject to
a soft ridge penalty on year-to-year targeting change. Both paths share
`.OptTargetingMsObjective()`; they differ only in whether effort is
supplied or derived.

## Usage

``` r
.OptTargetingMultiStock(
  Proj,
  Year,
  TSIndex,
  sim,
  StockNames,
  FleetNames,
  Effort,
  lambda = NULL,
  n_recent = 5,
  minEffort = 1e-08,
  tol = 1e-06,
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

- Effort:

  Numeric vector of length `nFleet`. Fixed fleet effort for this year
  (from the MP's `Effort` advice) - not optimised.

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

- maxEval:

  Integer (default `500`). Maximum function evaluations allowed across
  the BFGS and Nelder-Mead phases combined.

## Value

A named list with elements:

- `Delta`:

  Numeric matrix `[nFleet x nStock]`. Final targeting weights: the
  `[nFleet x nComplex]` solution multiplied by each stock's previous
  share of its complex weight (see `.ExpandComplexDelta()`).
  Fleets/complexes not actively re-optimised retain their previous
  value.

- `converged`:

  Logical. `TRUE` if the BFGS or Nelder-Mead optimiser reported
  convergence.

- `ActiveComplex`:

  Logical matrix `[nFleet x nComplex]`. Which complexes are considered
  active for each fleet based on recent targeting history.

## Details

The catch objective for each active fleet is `sum(log1p(Catch_s))` over
the member stocks of the fleet's active complexes, where `Catch_s` is
landings + discards (biomass) for stock `s` at the trial targeting
weights. `log1p` is a concave transform: it gives diminishing weight to
additional catch of an already-abundant complex, which discourages the
optimiser from collapsing onto whichever single complex is most
catchable.

## See also

[`.OptEffortChoke()`](https://msetool.openmse.com/reference/dot-OptEffortChoke.md)
for the TAC-based counterpart this function mirrors.
