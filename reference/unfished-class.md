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
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [693ms]
#> ✔ Initialized hist object [553ms]
#> ✔ Calculated equilibrium unfished conditions [484ms]
#> ✔ Calculated dynamic unfished conditions [59ms]
#> ✔ Optimized catchability (q) for final depletion [62ms]
#> ✔ Calculated MSY reference points [110ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [564ms]
#> ✔ Generated historical data [45ms]
#> ✔ `Simulate()` completed [2.8s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
unf  <- Unfished(Hist)
eq   <- Equilibrium(unf)
dyn  <- Dynamic(unf)
```
