# Plot the Maturity-at-Age Schedule

`PlotMaturity()` arranges every plot related to a stock's
[maturity](https://msetool.openmse.com/reference/maturity-class.md)
object – the mean maturity-at-age curve (`PlotMaturityCurve()`), the
maturity-at-length curve (when `Maturity@MeanAtLength` is populated),
and the maturity-at-weight curve (when `Maturity@MeanAtWeight` is
populated) – into a single figure with
[`patchwork::wrap_plots()`](https://patchwork.data-imaginist.com/reference/wrap_plots.html).

## Usage

``` r
PlotMaturity(
  object,
  Sim = NULL,
  byStock = FALSE,
  Years = NULL,
  units = TRUE,
  Stocks = NULL,
  probs = c(0.05, 0.95)
)

PlotMaturityCurve(
  object,
  Sim = NULL,
  byStock = FALSE,
  Years = NULL,
  units = TRUE,
  Stocks = NULL,
  x = c("Age", "Length", "Weight"),
  probs = c(0.05, 0.95)
)
```

## Arguments

- object:

  An [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md),
  [mse](https://msetool.openmse.com/reference/mse-class.md), or
  [stock](https://msetool.openmse.com/reference/stock-class.md) object.

- Sim:

  Integer or `NULL` (default). Which simulation replicate to plot.
  `NULL` takes the median across all simulations, cell by cell, and adds
  a `probs` quantile ribbon behind it (unless `nSim == 1` or values
  constant across simulations.

- byStock:

  Logical. `FALSE` (default) draws each stock as its own colored line;
  `TRUE` facets by `Stock`.

- Years:

  Optional numeric vector, or `"all"`. Default `NULL` shows each
  independent curve's own last calendar year, labelled by year in the
  legend (legend dropped if the curve is constant over that year).
  `"all"` shows every available year. Both `NULL` and `"all"` collapse
  consecutive years with an identical curve to just the breakpoint
  years. A numeric vector shows exactly those years, uncompressed.

- units:

  Logical or a character unit string. `TRUE` (default) labels axes with
  the relevant `Units` slot (e.g. `Ages@Units`; also
  `Length@Units`/`Weight@Units` for
  [`PlotLengthCurve()`](https://msetool.openmse.com/reference/PlotLength.md)/
  [`PlotWeightCurve()`](https://msetool.openmse.com/reference/PlotWeight.md)).
  `FALSE` suppresses unit labelling. For
  [`PlotLengthCurve()`](https://msetool.openmse.com/reference/PlotLength.md)/[`PlotWeightCurve()`](https://msetool.openmse.com/reference/PlotWeight.md)
  only, a unit string (e.g. `"cm"`, `"kg"`) relabels *and rescales* the
  y-axis into that unit; an unconvertible unit is an error. No effect
  beyond the x-axis label for the unitless-proportion plots
  (`PlotMaturityCurve()`,
  [`PlotSelectivityCurve()`](https://msetool.openmse.com/reference/PlotSelectivity.md),
  etc.).

- Stocks:

  Character or numeric vector. Restrict the plot to specific stocks,
  either by name (matching
  [`StockNames()`](https://msetool.openmse.com/reference/Names.md)) or
  by index. Default `NULL` (all stocks).

- probs:

  Numeric vector of length 2. Lower and upper quantiles of the
  across-simulation ribbon drawn when `Sim = NULL`. Default
  `c(0.05, 0.95)`. Ignored when `Sim` is a specific replicate.

- x:

  `PlotMaturityCurve()` only. `"Age"` (default), `"Length"`, or
  `"Weight"` – `"Weight"` projects the curve through the stock's
  `[Weight()]` age-weight key (`@AWK`) onto a weight axis, and requires
  `Weight@CVatAge` to be set.

## Value

`PlotMaturityCurve()` returns a `ggplot` object; `PlotMaturity()`
returns a `patchwork` object (or a plain `ggplot` when only the
age-based curve is available).

## See also

[plot_schedule](https://msetool.openmse.com/reference/plot_schedule.md)
