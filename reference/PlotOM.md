# Plot an Operating Model Summary

`PlotOM()` arranges a summary of the main contents of an operating model
into one figure: length-at-age, weight-at-age, natural mortality,
fishery selectivity with maturity (and retention, when any fleet retains
less than all of its catch), historical fishing effort, and the
stock-recruit relationship. Panels for stock transitions
([`PlotHerm()`](https://msetool.openmse.com/reference/PlotHerm.md)) and
spatial structure
([`PlotSpatial()`](https://msetool.openmse.com/reference/PlotSpatial.md))
are added when the operating model has them.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) on an
[om](https://msetool.openmse.com/reference/om-class.md) object calls
`PlotOM()`.

## Usage

``` r
PlotOM(
  object,
  Sim = NULL,
  byStock = FALSE,
  byFleet = NULL,
  Stocks = NULL,
  Years = NULL,
  probs = c(0.05, 0.95)
)

# S4 method for class 'om,ANY'
plot(x, y, ...)
```

## Arguments

- object:

  An [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- Sim:

  Integer or `NULL` (default). Which simulation replicate to plot.
  `NULL` takes the median across all simulations, cell by cell, and adds
  a `probs` quantile ribbon behind it (unless `nSim == 1` or values
  constant across simulations.

- byStock, byFleet:

  See
  [`PlotSelectivity()`](https://msetool.openmse.com/reference/PlotSelectivity.md).
  `byStock = FALSE` (default) draws each stock as its own line on the
  same panel.

- Stocks:

  Character or numeric vector. Restrict the plot to specific stocks,
  either by name (matching
  [`StockNames()`](https://msetool.openmse.com/reference/Names.md)) or
  by index. Default `NULL` (all stocks).

- Years:

  Optional numeric vector, or `"all"`. Default `NULL` shows each
  independent curve's own last calendar year, labelled by year in the
  legend (legend dropped if the curve is constant over that year).
  `"all"` shows every available year. Both `NULL` and `"all"` collapse
  consecutive years with an identical curve to just the breakpoint
  years. A numeric vector shows exactly those years, uncompressed.

- probs:

  Numeric vector of length 2. Lower and upper quantiles of the
  across-simulation ribbon drawn when `Sim = NULL`. Default
  `c(0.05, 0.95)`. Ignored when `Sim` is a specific replicate.

- x:

  An [om](https://msetool.openmse.com/reference/om-class.md) object.

- y:

  Unused.

- ...:

  Additional arguments passed to `PlotOM()`.

## Value

A `patchwork` object.

## Details

The [om](https://msetool.openmse.com/reference/om-class.md) object is
populated with
[`PopulateOM()`](https://msetool.openmse.com/reference/PopulateOM.md) if
it is not already. See
[`PlotStock()`](https://msetool.openmse.com/reference/PlotStock.md),
[`PlotFleet()`](https://msetool.openmse.com/reference/PlotFleet.md), and
[`PlotData()`](https://msetool.openmse.com/reference/plot_data.md) for
more detail on the stocks, fleets, and data.

## See also

[`PlotStock()`](https://msetool.openmse.com/reference/PlotStock.md),
[`PlotFleet()`](https://msetool.openmse.com/reference/PlotFleet.md),
[`PlotData()`](https://msetool.openmse.com/reference/plot_data.md),
[plot_schedule](https://msetool.openmse.com/reference/plot_schedule.md)

## Examples

``` r
# \donttest{
PlotOM(SingleStockOM)

plot(MultiStockOM)

plot(HermOM)

# }
```
