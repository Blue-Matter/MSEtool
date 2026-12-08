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
#> ✔ Populated OM [506ms]
#> ✔ Initialized hist object [374ms]
#> ✔ Calculated equilibrium unfished conditions [334ms]
#> ✔ Calculated dynamic unfished conditions [19ms]
#> ✔ Optimized catchability (q) for final depletion [36ms]
#> ✔ Calculated MSY reference points [63ms]
#> ✔ Calculated historical fishery dynamics [5ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [321ms]
#> ✔ Generated historical data [52ms]
#> ✔ `Simulate()` completed [1.9s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
MSE <- Project(Hist, 'IndexRate')
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 1 MP ────────────────
#> ✔ Prepared projections [54ms]
#> ✔ [1/1] IndexRate [1.2s]
#> ✔ `Project()` completed [1.3s]
#> ! 2 warnings, 1 assumption recorded. Use `Log(mse)` to view.
if (requireNamespace('gganimate', quietly = TRUE)) {
  R <- ReplayMP(MSE, 'IndexRate', Sim = 1)
  ReplayPanels(R, R$Table$Year[5], 'HCR')
}

# }
```
