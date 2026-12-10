# `unfished` Class

Stores unfished equilibrium and dynamic population states, used as the
baseline reference for calculating biological reference points.

## Usage

``` r
Unfished(object)

Equilibrium(unfished)

Dynamic(unfished)
```

## Arguments

- object:

  A `hist` or `mse` object.

- unfished:

  An `unfished` object.

## Value

- `Unfished()` returns an `unfished` object

- `Equilibrium()` returns a
  [popdynamics](https://msetool.openmse.com/reference/popdynamics-class.md)
  object

- `Dynamic()` returns a
  [popdynamics](https://msetool.openmse.com/reference/popdynamics-class.md)
  object

## Details

Three accessor functions are provided:

- `Unfished()` extracts the `unfished` object from a `hist` or `mse`
  object

- `Equilibrium()` extracts the equilibrium population dynamics

- `Dynamic()` extracts the dynamic population dynamics

## Slots

- `Equilibrium`:

  Unfished equilibrium population dynamics. A
  [popdynamics](https://msetool.openmse.com/reference/popdynamics-class.md)
  object.

- `Dynamic`:

  Unfished dynamic population dynamics. A
  [popdynamics](https://msetool.openmse.com/reference/popdynamics-class.md)
  object.

- `Misc`:

  Miscellaneous list for additional outputs.

## See also

[popdynamics](https://msetool.openmse.com/reference/popdynamics-class.md)

openMSE Technical Manual: [Unfished
Conditions](https://docs.openmse.com/tech-unfished.html)

## Examples

``` r
# \donttest{
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [707ms]
#> ✔ Initialized hist object [551ms]
#> ✔ Calculated equilibrium unfished conditions [492ms]
#> ✔ Calculated dynamic unfished conditions [29ms]
#> ✔ Optimized catchability (q) for final depletion [92ms]
#> ✔ Calculated MSY reference points [107ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [550ms]
#> ✔ Generated historical data [45ms]
#> ✔ `Simulate()` completed [2.8s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
unf  <- Unfished(Hist)
eq   <- Equilibrium(unf)
dyn  <- Dynamic(unf)
# }
```
