# Plot the Selectivity Schedule

`PlotSelectivity()` arranges every plot related to a fleet's
[selectivity](https://msetool.openmse.com/reference/selectivity-class.md)
object – the age-based curve (`PlotSelectivityCurve()`), the
length-based curve (when `Selectivity@MeanAtLength` is populated), and
the weight-based curve (when `Selectivity@MeanAtWeight` is populated) –
into a single figure with
[`patchwork::wrap_plots()`](https://patchwork.data-imaginist.com/reference/wrap_plots.html).

## Usage

``` r
PlotSelectivity(
  object,
  Sim = NULL,
  byStock = FALSE,
  byFleet = NULL,
  Years = NULL,
  units = TRUE,
  Stocks = NULL,
  Stock = NULL,
  probs = c(0.05, 0.95),
  IncRetention = FALSE,
  IncMaturity = FALSE
)

PlotSelectivityCurve(
  object,
  Sim = NULL,
  byStock = FALSE,
  byFleet = NULL,
  Years = NULL,
  units = TRUE,
  Stocks = NULL,
  Stock = NULL,
  x = c("Age", "Length", "Weight"),
  probs = c(0.05, 0.95),
  IncRetention = FALSE,
  IncMaturity = FALSE
)
```

## Arguments

- object:

  A [fleet](https://msetool.openmse.com/reference/fleet-class.md)
  object, or an [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- Sim:

  Integer or `NULL` (default). Which simulation replicate to plot.
  `NULL` takes the median across all simulations, cell by cell, and adds
  a `probs` quantile ribbon behind it (unless `nSim == 1` or values
  constant across simulations.

- byStock, byFleet:

  `TRUE`, `FALSE`, or `NULL`. Curves are never summed or averaged across
  stocks or fleets. `TRUE` facets by `Stock`/`Fleet`; `FALSE` draws each
  stock/fleet as its own colored line on the same panel. `byStock`
  defaults to `FALSE`. `byFleet` defaults to `NULL`, which facets when
  `object` has more than one fleet. When both stocks and fleets would
  need a color, the second variable is drawn with linetype, or faceted
  when linetype is used for year.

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
  ([`PlotMaturityCurve()`](https://msetool.openmse.com/reference/PlotMaturity.md),
  `PlotSelectivityCurve()`, etc.).

- Stocks:

  Character or numeric vector. Restrict the plot to specific stocks,
  either by name (matching
  [`StockNames()`](https://msetool.openmse.com/reference/Names.md)) or
  by index. Default `NULL` (all stocks).

- Stock:

  A [stock](https://msetool.openmse.com/reference/stock-class.md) object
  supplying the biology needed to populate a bare
  [fleet](https://msetool.openmse.com/reference/fleet-class.md) `object`
  (`Length`/`Weight` for projecting onto those axes, etc.). Ignored
  otherwise. Default `NULL` uses an example stock, with a message noting
  this.

- probs:

  Numeric vector of length 2. Lower and upper quantiles of the
  across-simulation ribbon drawn when `Sim = NULL`. Default
  `c(0.05, 0.95)`. Ignored when `Sim` is a specific replicate.

- IncRetention, IncMaturity:

  Logical. Add the fleet's retention curve (dashed, in the fleet's
  color) and the stock's maturity curve (dotted, grey) to the
  selectivity curve (solid)? Default `FALSE`. With either set, each
  curve is shown for its last year (or the last of `Years`), colored by
  fleet and faceted by stock (and by MP for
  [mse](https://msetool.openmse.com/reference/mse-class.md) objects). In
  `PlotSelectivity()`, the curves are added to every panel.

- x:

  `PlotSelectivityCurve()` only. `"Age"` (default), `"Length"`, or
  `"Weight"`. `"Length"` projects the curve through the stock's
  `[Length()]` age-length key (`@ALK`) onto a length axis instead – e.g.
  `PlotWeightCurve(x = "Length")` gives the weight-length relationship,
  `PlotMaturityCurve(x = "Length")` gives maturity-at-length. The length
  axis is always labelled in the stock's native `Length@Units`,
  independent of `units`. `"Weight"` projects the curve through the
  stock's `[Weight()]` age-weight key (`@AWK`) onto a weight axis;
  requires `Weight@CVatAge` to be set.

## Value

`PlotSelectivityCurve()` returns a `ggplot` object; `PlotSelectivity()`
returns a `patchwork` object (or a plain `ggplot` when only the
age-based curve is available).

## See also

[plot_schedule](https://msetool.openmse.com/reference/plot_schedule.md)
