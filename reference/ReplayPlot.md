# Plot One Year of an MP Replay

Draws the
[`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md) panels
of one management year together, below a timeline of when the advice is
calculated, the data available to the MP, and the period the advice
applies to.

## Usage

``` r
ReplayPlot(
  Replay,
  Year,
  Panels = NULL,
  ncol = NULL,
  Title = TRUE,
  Subtitle = TRUE,
  Caption = TRUE,
  Timeline = TRUE,
  IndexLabels = NULL,
  Modify = NULL
)

# S3 method for class 'mpreplay'
plot(x, Year, ...)
```

## Arguments

- Replay:

  An object returned by
  [`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md).

- Year:

  A management year in `Replay$Table$Year`.

- Panels:

  Names of the panels to include (`names(Replay$Animations)`), in order.
  `NULL` (default) includes all of them.

- ncol:

  Number of columns. `NULL` (default) puts up to three plots in one row,
  and more in two rows.

- Title, Subtitle, Caption:

  Text above (`Title`, `Subtitle`) and below (`Caption`) the figure.
  `TRUE` (default) gives the MP name (`Title`), the advice in orange
  with how it was calculated above the timeline (`Subtitle`), and the
  simulation with a key to the shading and lines (`Caption`). `FALSE`
  leaves the text out, e.g. when the figure has a caption in a report. A
  character string replaces the text.

- Timeline:

  Logical. Draw the management timeline above the plots?

- IndexLabels:

  Named character vector of panel labels for the `Index` plot, e.g.
  `c(CPUE = 'Longline CPUE')`. Indices that are not named keep their
  names.

- Modify:

  A function with arguments for the list of panels (`ggplot` objects
  named as in `Replay$Animations`) and the management year, that returns
  the list of panels to draw, e.g. with added layers or changed labels.
  `NULL` (default) draws the panels unchanged.

- x:

  An object returned by
  [`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md).

- ...:

  For [`plot()`](https://rdrr.io/r/graphics/plot.default.html),
  arguments passed to `ReplayPlot()`.

## Value

A `patchwork` object.

## Details

The timeline shows the data available to the MP (blue), the time steps
without data when the advice is calculated (grey, the `DataLag`), the
time step the advice is calculated (triangle), and the period it applies
to (orange), up to the next management year. The `Index`, `Biomass`,
`Status`, and `Catch` plots are shaded over the same grey and orange
periods, and the TAC is drawn over the period it applies to in the
`Catch` plot.

When the MP records the units in which its harvest control rule is
specified (see
[`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md)), the
`HCR` plot has a top axis, and the `Biomass` plot a right axis, in those
units for the year shown.

## Functions

- `plot(mpreplay)`:
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) method for
  objects returned by
  [`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md).

## See also

[`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md),
[`ReplayAnimate()`](https://msetool.openmse.com/reference/ReplayAnimate.md),
[`ReplayPanels()`](https://msetool.openmse.com/reference/ReplayPanels.md)

## Examples

``` r
# \donttest{
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [695ms]
#> ✔ Initialized hist object [509ms]
#> ✔ Calculated equilibrium unfished conditions [521ms]
#> ✔ Calculated dynamic unfished conditions [31ms]
#> ✔ Optimized catchability (q) for final depletion [61ms]
#> ✔ Calculated MSY reference points [108ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [557ms]
#> ✔ Generated historical data [47ms]
#> ✔ `Simulate()` completed [2.8s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
MSE <- Project(Hist, 'IndexRate')
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 1 MP ────────────────
#> ✔ Prepared projections [119ms]
#> ✔ [1/1] IndexRate [1.8s]
#> ✔ `Project()` completed [2.0s]
#> ! 2 warnings, 1 assumption recorded. Use `Log(mse)` to view.
if (requireNamespace('gganimate', quietly = TRUE)) {
  R <- ReplayMP(MSE, 'IndexRate', Sim = 1)
  ReplayPlot(R, R$Table$Year[3])
  ReplayPlot(R, R$Table$Year[3], Title = 'IndexRate', Caption = FALSE)
  plot(R, R$Table$Year[3], Panels = c('Status', 'Catch'))
}

# }
```
