# Plot MSE Performance

Plots of management procedure performance from one or more
[mse](https://msetool.openmse.com/reference/mse-class.md) objects, drawn
with the plotting functions of the Slick package. Each function converts
`object` with
[`MSE2Slick()`](https://msetool.openmse.com/reference/MSE2Slick.md) and
passes the result to the matching Slick function:

## Usage

``` r
PlotKobe(object, Complex = NULL, Years = NULL, Limit = c(0.4, 1), ...)

PlotTradeoff(object, PMs = NULL, xPI = 1, yPI = 2, ...)

PlotPMBoxplot(object, PMs = NULL, PI = NULL, ...)

PlotQuilt(object, PMs = NULL, ...)

PlotSpider(object, PMs = NULL, ...)

PlotPMTimeseries(object, PI = 1, Code = NULL, Target = NULL, Limit = NULL, ...)
```

## Arguments

- object:

  An [mse](https://msetool.openmse.com/reference/mse-class.md) object, a
  named list of
  [mse](https://msetool.openmse.com/reference/mse-class.md) objects (one
  per operating model; see
  [`MSE2Slick()`](https://msetool.openmse.com/reference/MSE2Slick.md)),
  or a `Slick` object returned by
  [`MSE2Slick()`](https://msetool.openmse.com/reference/MSE2Slick.md).

- Complex:

  Character, or `NULL` (default: the first complex). The stock or
  complex shown in the Kobe plot.

- Years:

  Numeric, or `NULL` (default: the years the MPs are active). The
  calendar years of the Kobe plot.

- Limit:

  For `PlotKobe()`, the limits of SB/SBMSY and F/FMSY. Default
  `c(0.4, 1)`. For `PlotPMTimeseries()`, a numeric vector named by
  `Code` giving the limit lines, or `NULL` for the defaults of
  [`MSE2Slick()`](https://msetool.openmse.com/reference/MSE2Slick.md).

- ...:

  Additional arguments passed to the Slick plotting function.

- PMs:

  A list of performance-metric specifications, or `NULL` (default) for
  [`DefaultSlickPMs()`](https://msetool.openmse.com/reference/DefaultSlickPMs.md).
  See
  [`MSE2Slick()`](https://msetool.openmse.com/reference/MSE2Slick.md).
  Ignored when `object` is a `Slick` object.

- xPI, yPI:

  The performance metrics on the x and y axes of `PlotTradeoff()`, by
  position or code.

- PI:

  The performance metric (for `PlotPMBoxplot()`) or time-series variable
  (for `PlotPMTimeseries()`) to plot, by position or code.

- Code:

  Character. The time-series variables available to
  `PlotPMTimeseries()`, or `NULL` (default) for
  `c('SB_SBMSY', 'F_FMSY', 'Landings')`.

- Target:

  Numeric vector named by `Code`, or `NULL` (default). The target lines
  of `PlotPMTimeseries()`.

## Value

The plot returned by the Slick function.

## Details

- `PlotKobe()`: SB/SBMSY against F/FMSY
  ([`Slick::plotKobe()`](https://slick.bluematterscience.com/reference/plotKobe.html)).

- `PlotTradeoff()`: one performance metric against another
  ([`Slick::plotTradeoff()`](https://slick.bluematterscience.com/reference/plotTradeoff.html)).

- `PlotPMBoxplot()`: the distribution of each performance metric across
  simulations
  ([`Slick::plotBoxplot()`](https://slick.bluematterscience.com/reference/plotBoxplot.html)).

- `PlotQuilt()`: a table of performance metrics by MP
  ([`Slick::plotQuilt()`](https://slick.bluematterscience.com/reference/plotQuilt.html)).

- `PlotSpider()`: performance metrics on a radial plot
  ([`Slick::plotSpider()`](https://slick.bluematterscience.com/reference/plotSpider.html)).

- `PlotPMTimeseries()`: time series of a stock status or catch variable
  by MP
  ([`Slick::plotTimeseries()`](https://slick.bluematterscience.com/reference/plotTimeseries.html)).

Requires the Slick package.

## See also

[`MSE2Slick()`](https://msetool.openmse.com/reference/MSE2Slick.md),
[`DefaultSlickPMs()`](https://msetool.openmse.com/reference/DefaultSlickPMs.md),
[PM](https://msetool.openmse.com/reference/PM.md),
[plot_hist](https://msetool.openmse.com/reference/plot_hist.md)

openMSE Technical Manual: [Visualizing Performance with
Slick](https://docs.openmse.com/performance.html#sec-performance-slick)

## Examples

``` r
# \donttest{
if (requireNamespace('Slick', quietly = TRUE)) {
  MSE <- runMSE(SingleStockOM, MPs = c('CurrentCatch', 'AverageCatch'), nSim = 4)
  PlotKobe(MSE)
  if (requireNamespace('cowplot', quietly = TRUE))
    PlotTradeoff(MSE)
  PlotPMBoxplot(MSE)
  if (requireNamespace('flextable', quietly = TRUE))
    PlotQuilt(MSE)
  PlotPMTimeseries(MSE, PI = 'F_FMSY')
}
#> ── `Simulate()` · OM Single Stock - Single Fleet · 4 sims ──────────────────────
#> ✔ Populated OM [896ms]
#> ✔ Initialized hist object [287ms]
#> ✔ Calculated equilibrium unfished conditions [254ms]
#> ✔ Calculated dynamic unfished conditions [18ms]
#> ✔ Optimized catchability (q) for final depletion [57ms]
#> ✔ Calculated MSY reference points [115ms]
#> ✔ Calculated historical fishery dynamics [4ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [265ms]
#> ✔ Generated historical data [37ms]
#> ✔ `Simulate()` completed [2.1s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
#> ── `Project()` · OM Single Stock - Single Fleet · 4 sims · 2 MPs ───────────────
#> ✔ Prepared projections [56ms]
#> ✔ [1/2] CurrentCatch [1.4s]
#> ✔ [2/2] AverageCatch [1.4s]
#> ✔ `Project()` completed [3.0s]
#> ! 2 warnings, 1 assumption recorded. Use `Log(mse)` to view.

# }
```
