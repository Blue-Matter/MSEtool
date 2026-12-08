# Plot All Fishery Schedules for a Fleet

Runs every fleet-related `Plot*()` function against a
[fleet](https://msetool.openmse.com/reference/fleet-class.md) object:
[`PlotSelectivity()`](https://msetool.openmse.com/reference/PlotSelectivity.md),
[`PlotRetention()`](https://msetool.openmse.com/reference/PlotRetention.md),
[`PlotDiscardMortality()`](https://msetool.openmse.com/reference/PlotDiscardMortality.md),
[`PlotCatchability()`](https://msetool.openmse.com/reference/PlotCatchability.md),
and
[`PlotClosure()`](https://msetool.openmse.com/reference/PlotClosure.md)
(omitted when no closure is specified).

## Usage

``` r
PlotFleet(
  Fleet,
  Stock = NULL,
  byStock = FALSE,
  byFleet = NULL,
  Stocks = NULL,
  Years = NULL,
  probs = c(0.05, 0.95),
  silent = FALSE
)

# S4 method for class 'fleet,ANY'
plot(x, y, ...)
```

## Arguments

- Fleet:

  A [fleet](https://msetool.openmse.com/reference/fleet-class.md)
  object, or an [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- Stock:

  A [stock](https://msetool.openmse.com/reference/stock-class.md) object
  supplying the biology needed to populate a bare
  [fleet](https://msetool.openmse.com/reference/fleet-class.md) `Fleet`.
  Ignored otherwise. Default `NULL` uses an example stock, with a
  message noting this.

- byStock:

  Logical. Passed to each `Plot*()` function. `FALSE` (default) draws
  each stock as its own colored line; `TRUE` facets by stock. The
  closure plot always facets by stock.

- byFleet:

  Logical. Facet by fleet? Passed to each `Plot*()` function. Default
  `NULL` facets automatically when `Fleet` has more than one fleet.

- Stocks:

  Character or numeric vector. Restrict the plots to specific stocks,
  either by name (matching
  [`StockNames()`](https://msetool.openmse.com/reference/Names.md)) or
  by index. Default `NULL` (all stocks).

- Years:

  Optional numeric vector, or `"all"`. Default `NULL` plots every
  available year.

- probs:

  Numeric vector of length 2. Lower/upper quantiles for simulation
  envelopes. Default `c(0.05, 0.95)`.

- silent:

  Logical. If `TRUE`, the returned list doesn't announce what it
  contains when printed at the console (see
  [`print.PlotFleetList()`](https://msetool.openmse.com/reference/print.PlotFleetList.md)).
  Default `FALSE`.

- x:

  A [fleet](https://msetool.openmse.com/reference/fleet-class.md)
  object.

- y:

  Unused.

- ...:

  Additional arguments passed to `PlotFleet()`.

## Value

A named list of `ggplot`/`patchwork` objects: `Selectivity`,
`Retention`, `DiscardMortality`, `Effort`, `Catchability`, `Closure`
(omitted when no closure is specified).

## See also

[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md),
[`PlotSelectivity()`](https://msetool.openmse.com/reference/PlotSelectivity.md),
[`PlotRetention()`](https://msetool.openmse.com/reference/PlotRetention.md),
[`PlotDiscardMortality()`](https://msetool.openmse.com/reference/PlotDiscardMortality.md),
[`PlotEffort()`](https://msetool.openmse.com/reference/PlotEffort.md),
[`PlotCatchability()`](https://msetool.openmse.com/reference/PlotCatchability.md),
[`PlotClosure()`](https://msetool.openmse.com/reference/PlotClosure.md)
