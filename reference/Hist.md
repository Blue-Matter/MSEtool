# `hist` Class and Accessor

The [hist](https://msetool.openmse.com/reference/hist-class.md) object
stores the complete historical time-series generated during a MSE
spool-up, including population dynamics, exploitation history, reference
points, and observational data. See
[hist](https://msetool.openmse.com/reference/hist-class.md) for full
documentation of all slots.

## Usage

``` r
Hist(MSE = NULL)
```

## Arguments

- MSE:

  An [mse](https://msetool.openmse.com/reference/mse-class.md) object.
  If `NULL` (default), an empty
  [hist](https://msetool.openmse.com/reference/hist-class.md) object is
  returned.

## Value

A [hist](https://msetool.openmse.com/reference/hist-class.md) object.

## Details

`hist` objects are created by
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md).
`Hist()` recovers the `hist` object from an
[mse](https://msetool.openmse.com/reference/mse-class.md) object,
combining the historical time-series in `MSE@Hist` with the operating
model, reference points, and historical data stored in the `mse` object.

## See also

[hist](https://msetool.openmse.com/reference/hist-class.md),
[mse](https://msetool.openmse.com/reference/mse-class.md),
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md),
[`Project()`](https://msetool.openmse.com/reference/Project.md)

openMSE Technical Manual: [An Example
MSE](https://docs.openmse.com/start-example-mse.html)

## Examples

``` r
OM <- SingleStockOM
pYear(OM) <- 10
Hist <- Simulate(OM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [681ms]
#> ✔ Initialized hist object [532ms]
#> ✔ Calculated equilibrium unfished conditions [480ms]
#> ✔ Calculated dynamic unfished conditions [43ms]
#> ✔ Optimized catchability (q) for final depletion [63ms]
#> ✔ Calculated MSY reference points [115ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [550ms]
#> ✔ Generated historical data [46ms]
#> ✔ `Simulate()` completed [2.8s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
# \donttest{
MSE  <- Project(Hist, MPs = 'CurrentCatch')
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 1 MP ────────────────
#> ✔ Prepared projections [87ms]
#> ✔ [1/1] CurrentCatch [535ms]
#> ✔ `Project()` completed [715ms]
#> ! 2 warnings, 1 assumption recorded. Use `Log(mse)` to view.
MSE2 <- Project(Hist(MSE), MPs = 'NoFishing')
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 1 MP ────────────────
#> ✔ Prepared projections [73ms]
#> ✔ [1/1] NoFishing [387ms]
#> ✔ `Project()` completed [565ms]
#> ℹ 1 assumption recorded. Use `Log(mse)` to view.
# }
```
