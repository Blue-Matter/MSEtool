# Plot Fishing Effort

For a bare [fleet](https://msetool.openmse.com/reference/fleet-class.md)
or [om](https://msetool.openmse.com/reference/om-class.md) `object`
(nothing simulated yet), `PlotEffort()` plots the specified input effort
trend (`PlotEffortCurve()`, `Fleet@Effort@Effort`, historical years
only). For a
[hist](https://msetool.openmse.com/reference/hist-class.md)/[mse](https://msetool.openmse.com/reference/mse-class.md)
`object`, it plots the realized historical/projection effort trajectory.

## Usage

``` r
PlotEffort(
  object,
  Stock = NULL,
  units = NULL,
  byStock = FALSE,
  byFleet = NULL,
  Stocks = NULL,
  probs = c(0.05, 0.95),
  nsim = 0,
  Years = NULL,
  free_y = NULL,
  IncHist = TRUE,
  byMP = FALSE,
  AggregateYear = NULL,
  IncCV = TRUE
)

PlotEffortCurve(
  object,
  Stock = NULL,
  units = NULL,
  byStock = FALSE,
  byFleet = NULL,
  Stocks = NULL,
  probs = c(0.05, 0.95),
  nsim = 0,
  Years = NULL,
  free_y = NULL
)
```

## Arguments

- object:

  A [fleet](https://msetool.openmse.com/reference/fleet-class.md)
  object, an [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object, or a
  [data](https://msetool.openmse.com/reference/data-class.md) object
  (plots `Effort(object)` directly).

- Stock:

  A [stock](https://msetool.openmse.com/reference/stock-class.md) object
  supplying the biology needed to populate a bare
  [fleet](https://msetool.openmse.com/reference/fleet-class.md)
  `object`. Ignored otherwise. Default `NULL` uses an example stock,
  with a message noting this.

- units:

  Character or `NULL`. `NULL` (default) uses the coarsest unit common to
  every plotted fleet (`"Effort"`, `"Trips"`, or `"Anglers"`, depending
  on what each fleet's
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md) object
  supplies). Set explicitly to force one; requesting a unit some fleet
  lacks the data for is an error.

- byStock, byFleet:

  `TRUE` facets by stock/fleet. `byStock` defaults to `FALSE` (a line
  per stock); `byFleet` defaults to `NULL`, which facets when `object`
  has more than one fleet. `byFleet = FALSE` sums effort across fleets
  instead of faceting/coloring by fleet (only when every summed fleet
  shares the same `units`).

- Stocks:

  Character or numeric vector. Restrict the plot to specific stocks,
  either by name (matching
  [`StockNames()`](https://msetool.openmse.com/reference/Names.md)) or
  by index. Default `NULL` (all stocks).

- probs:

  Numeric vector of length 2. Lower and upper quantiles of the
  across-simulation ribbon. Default `c(0.05, 0.95)`.

- nsim:

  Integer. Number of individual simulation trajectories to overlay as
  thin lines, in addition to the median/ribbon. Default `0`.

- Years:

  Optional numeric vector, or `"all"`. Default `NULL` plots every
  available year.

- free_y:

  Logical. Free the y-axis scale across facets? Default `NULL` resolves
  to `TRUE`.

- IncHist, byMP:

  Used only when `object` is a
  [hist](https://msetool.openmse.com/reference/hist-class.md)/[mse](https://msetool.openmse.com/reference/mse-class.md)
  object; see
  [plot_hist](https://msetool.openmse.com/reference/plot_hist.md).

- AggregateYear:

  For seasonal models, sum effort to calendar years; see
  [plot_hist](https://msetool.openmse.com/reference/plot_hist.md) and,
  for a [data](https://msetool.openmse.com/reference/data-class.md)
  `object`,
  [plot_data](https://msetool.openmse.com/reference/plot_data.md).

- IncCV:

  Logical. For a
  [data](https://msetool.openmse.com/reference/data-class.md) `object`,
  draw a band showing the observation CV; see
  [plot_data](https://msetool.openmse.com/reference/plot_data.md).
  Ignored otherwise.

## Value

`PlotEffortCurve()` returns a `ggplot` object; `PlotEffort()` returns a
`ggplot` object of realised effort when `object` is a
[hist](https://msetool.openmse.com/reference/hist-class.md)/[mse](https://msetool.openmse.com/reference/mse-class.md)
object, otherwise the `PlotEffortCurve()` plot.

## See also

[`Effort()`](https://msetool.openmse.com/reference/Effort.md),
[`PlotCatchability()`](https://msetool.openmse.com/reference/PlotCatchability.md),
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md)
