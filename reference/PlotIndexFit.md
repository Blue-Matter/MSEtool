# Plot Observed/Simulated Index Against the Underlying Population Trend

Overlays the `CPUE`/`Survey` index, on its own natural scale, against
the underlying population trend scaled to match it. Diagnostic for how
well an index tracks the simulated dynamics (hyperstability, error,
autocorrelation). See
[`IndexFitTable()`](https://msetool.openmse.com/reference/IndexFitTable.md)
for the matching parameter summary.

## Usage

``` r
PlotIndexFit(
  object,
  type = c("CPUE", "Survey"),
  Fleets = NULL,
  Stocks = NULL,
  probs = c(0.05, 0.95),
  nsim = 1,
  ribbon = FALSE,
  Years = NULL,
  IncHist = TRUE,
  free_y = TRUE
)
```

## Arguments

- object:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- type:

  Character. One of `"CPUE"` or `"Survey"`.

- Fleets:

  Character vector. Restrict to these fleet names. Default `NULL` (all
  fleets with a populated `type` index).

- Stocks:

  Character vector. Restrict to these stock/complex names (matching
  `names(object@OM@Complexes)`, or
  [`StockNames()`](https://msetool.openmse.com/reference/Names.md) when
  `Complexes` is unset). Default `NULL` (all).

- probs:

  Numeric vector of length 2. Lower and upper quantiles of the shaded
  ribbon across simulations. Only used when `ribbon = TRUE`. Default
  `c(0.05, 0.95)`.

- nsim:

  Integer. Number of individual simulation replicates to plot. Default
  `1`. Sims are chosen to span the range of overall trajectory outcomes
  (see Details), not just the first `nsim` sim IDs. When `nsim > 1`,
  panels are additionally faceted by `Sim` (see Details) – keep this
  small. Set to `0` to show only the median/ribbon summary (forces
  `ribbon = TRUE`).

- ribbon:

  Logical. Show the across-simulation median and `probs`-quantile ribbon
  instead of (or, if `nsim > 0`, in addition to) individual simulation
  lines. Default `FALSE`. See Details for why individual lines are the
  default.

- Years:

  Optional numeric vector. Subset the time series to these years before
  plotting.

- IncHist:

  Logical. For [mse](https://msetool.openmse.com/reference/mse-class.md)
  objects, include the historical period? Default `TRUE`. No effect for
  [hist](https://msetool.openmse.com/reference/hist-class.md) objects.

- free_y:

  Logical. Let each facet panel's y-axis scale independently. Default
  `TRUE`.

## Value

A `ggplot` object, or `NULL` invisibly if no populated `type` index is
found.

## Details

The `Index` series is plotted on its natural scale. The `True` (OM)
series is put on that same scale, per simulation, via
`Efficiency * NomIndex^Beta`.

Panels are faceted by `Fleet` (and `Stock` when more than one
stock/complex is plotted). For a single displayed simulation
(`nsim <= 1`) and an
[mse](https://msetool.openmse.com/reference/mse-class.md) object with
more than one MP, an `MP` facet column is added, with the historical
period repeated in every MP's panel so each line is unbroken across the
historical/projection boundary.

## See also

[`IndexFitTable()`](https://msetool.openmse.com/reference/IndexFitTable.md),
[`PlotCPUE()`](https://msetool.openmse.com/reference/plot_data.md),
[`PlotSurvey()`](https://msetool.openmse.com/reference/plot_data.md),
[`Biomass()`](https://msetool.openmse.com/reference/bio_timeseries.md),
[`Number()`](https://msetool.openmse.com/reference/Number.md)
