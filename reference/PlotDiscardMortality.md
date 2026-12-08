# Plot the Discard Mortality Schedule

`PlotDiscardMortality()` arranges every plot related to a fleet's
[discardmortality](https://msetool.openmse.com/reference/discardmortality-class.md)
object – the age-based curve (`PlotDiscardMortalityCurve()`) and the
length-based curve (when `DiscardMortality@MeanAtLength` is populated) –
into a single figure with
[`patchwork::wrap_plots()`](https://patchwork.data-imaginist.com/reference/wrap_plots.html).

## Usage

``` r
PlotDiscardMortality(
  object,
  Sim = NULL,
  byStock = FALSE,
  byFleet = NULL,
  Years = NULL,
  units = TRUE,
  Stocks = NULL,
  Stock = NULL,
  probs = c(0.05, 0.95)
)

PlotDiscardMortalityCurve(
  object,
  Sim = NULL,
  byStock = FALSE,
  byFleet = NULL,
  Years = NULL,
  units = TRUE,
  Stocks = NULL,
  Stock = NULL,
  x = c("Age", "Length"),
  probs = c(0.05, 0.95)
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
  [`PlotSelectivityCurve()`](https://msetool.openmse.com/reference/PlotSelectivity.md),
  etc.).

- Stocks:

  Character or numeric vector. Restrict the plot to specific stocks,
  either by name (matching
  [`StockNames()`](https://msetool.openmse.com/reference/Names.md)) or
  by index. Default `NULL` (all stocks).

- Stock:

  A [stock](https://msetool.openmse.com/reference/stock-class.md) object
  supplying the biology needed to populate a bare
  [fleet](https://msetool.openmse.com/reference/fleet-class.md)
  `object`. Ignored otherwise. Default `NULL` uses an example stock,
  with a message noting this.

- probs:

  Numeric vector of length 2. Lower and upper quantiles of the
  across-simulation ribbon drawn when `Sim = NULL`. Default
  `c(0.05, 0.95)`. Ignored when `Sim` is a specific replicate.

- x:

  `"Age"` (default) or `"Length"`. `"Length"` projects the curve through
  the stock's `[Length()]` age-length key (`@ALK`) onto a length axis
  instead – e.g. `PlotWeightCurve(x = "Length")` gives the weight-length
  relationship, `PlotMaturityCurve(x = "Length")` gives
  maturity-at-length. Not meaningful for
  [`PlotLengthCurve()`](https://msetool.openmse.com/reference/PlotLength.md)
  itself (see
  [`PlotLength()`](https://msetool.openmse.com/reference/PlotLength.md);
  length-at-length is a trivial identity, and errors if requested). The
  length axis is always labelled in the stock's native `Length@Units`,
  independent of `units`.

## Value

`PlotDiscardMortalityCurve()` returns a `ggplot` object;
`PlotDiscardMortality()` returns a `patchwork` object (or a plain
`ggplot` when only the age-based curve is available).

## See also

[plot_schedule](https://msetool.openmse.com/reference/plot_schedule.md)
