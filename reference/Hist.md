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
# \donttest{
OM <- SingleStockOM
pYear(OM) <- 10
Hist <- Simulate(OM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [663ms]
#> ✔ Initialized hist object [483ms]
#> ✔ Calculated equilibrium unfished conditions [469ms]
#> ✔ Calculated dynamic unfished conditions [27ms]
#> ✔ Optimized catchability (q) for final depletion [60ms]
#> ✔ Calculated MSY reference points [124ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [522ms]
#> ✔ Generated historical data [45ms]
#> ✔ `Simulate()` completed [2.6s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
MSE  <- Project(Hist, MPs = 'CurrentCatch')
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 1 MP ────────────────
#> ✔ Prepared projections [80ms]
#> ✔ [1/1] CurrentCatch [509ms]
#> ✔ `Project()` completed [681ms]
#> ! 2 warnings, 1 assumption recorded. Use `Log(mse)` to view.
MSE2 <- Project(Hist(MSE), MPs = 'NoFishing')
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 1 MP ────────────────
#> ✔ Prepared projections [73ms]
#> ✔ [1/1] NoFishing [376ms]
#> ✔ `Project()` completed [556ms]
#> ℹ 1 assumption recorded. Use `Log(mse)` to view.
# }
```
