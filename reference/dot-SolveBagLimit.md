# Solve the bag-limit regulations for one simulation and time step

Every constraint `c` gives a kept fraction \\\rho_c = E\[\min(X, B_c)\]
/ \mu_c\\, with \\X \sim NB(\mu_c, \theta_c)\\ the per-trip catch of
fish that clear all other retention rules. `"discard"` constraints scale
retention by \\\rho_c\\; `"stop"` constraints scale the fleet's fishing
time (effort) by the smallest \\\rho_c\\ on that fleet, with the number
of trips unchanged. \\\mu_c\\ is recomputed from the realised dynamics
until all \\\rho_c\\ are self-consistent, so lower total mortality under
the bag limit is accounted for.

## Usage

``` r
.SolveBagLimit(
  Proj,
  Year,
  TSIndex,
  Cons,
  EffortNominal = NULL,
  SolveEffort = NULL,
  maxit = 50,
  tol = 1e-07
)
```

## Arguments

- Proj:

  Single-sim `Proj` (from `.SliceSim()`).

- Year, TSIndex:

  Time step.

- Cons:

  Constraints from `.BagLimitConstraints()`.

- EffortNominal:

  Numeric `nFleet`. Effort before the bag limit, used when `SolveEffort`
  is `NULL`.

- SolveEffort:

  `NULL`, or `function(Proj, TimeFrac)` returning `list(Effort, Proj)`:
  effort (on the fishing-time scale) solved given the bag-limit
  retention already in `Proj` and the stop-mode fishing-time fraction
  `TimeFrac`. Used to nest the bag limit inside the TAC solve.

## Value

List with `Proj` (retention and effort for the solution), `Effort`,
`Scale` (`[Stock, Fleet]` retention multiplier), `TimeFrac`, `Trips`
(nominal trips per fleet, `NA` for fleets without a bag limit), `Solved`
(last `SolveEffort()` result) and `converged`.
