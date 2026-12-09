# Panels of One Year of an MP Replay

Returns the frames of
[`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md)
animations for one management year as separate `ggplot` objects, with
the same axes as the animations. Use
[`ReplayPlot()`](https://msetool.openmse.com/reference/ReplayPlot.md)
for the panels drawn together as one figure.

## Usage

``` r
ReplayPanels(Replay, Year, Panels = NULL)
```

## Arguments

- Replay:

  An object returned by
  [`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md).

- Year:

  A management year in `Replay$Table$Year`.

- Panels:

  Names of the panels to return (`names(Replay$Animations)`). `NULL`
  (default) returns all of them.

## Value

A `ggplot` object when `Panels` names one panel, otherwise a named list
of `ggplot` objects.

## See also

[`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md)

## Examples

``` r
# \donttest{
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [719ms]
#> ✔ Initialized hist object [501ms]
#> ✔ Calculated equilibrium unfished conditions [480ms]
#> ✔ Calculated dynamic unfished conditions [26ms]
#> ✔ Optimized catchability (q) for final depletion [49ms]
#> ✔ Calculated MSY reference points [93ms]
#> ✔ Calculated historical fishery dynamics [32ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [467ms]
#> ✔ Generated historical data [39ms]
#> ✔ `Simulate()` completed [2.6s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
MSE <- Project(Hist, 'IndexRate')
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 1 MP ────────────────
#> ✔ Prepared projections [100ms]
#> ✔ [1/1] IndexRate [1.6s]
#> ✔ `Project()` completed [1.8s]
#> ! 2 warnings, 1 assumption recorded. Use `Log(mse)` to view.
if (requireNamespace('gganimate', quietly = TRUE)) {
  R <- ReplayMP(MSE, 'IndexRate', Sim = 1)
  ReplayPanels(R, R$Table$Year[5], 'HCR')
}

# }
```
