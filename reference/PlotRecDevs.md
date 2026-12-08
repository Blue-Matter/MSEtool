# Plot Recruitment Deviations

Plots a stock's recruitment deviations
(`RecDevInit`/`RecDevHist`/`RecDevProj`; see
[srr](https://msetool.openmse.com/reference/srr-class.md))

## Usage

``` r
PlotRecDevs(
  object,
  Sim = NULL,
  byStock = FALSE,
  Stocks = NULL,
  probs = c(0.05, 0.95)
)
```

## Arguments

- object:

  A
  [stock](https://msetool.openmse.com/reference/stock-class.md)/[om](https://msetool.openmse.com/reference/om-class.md)/[hist](https://msetool.openmse.com/reference/hist-class.md)/[mse](https://msetool.openmse.com/reference/mse-class.md)
  object.

- Sim:

  Integer or `NULL` (default). Which simulation replicate to plot.
  `NULL` takes the median across all simulations and adds a `probs`
  quantile ribbon (unless `nSim == 1`).

- byStock:

  Logical. `FALSE` (default) draws each stock as its own colored line,
  with the period shown by linetype; `TRUE` facets by `Stock`.

- Stocks:

  Character or numeric vector. Restrict the plot to specific stocks,
  either by name (matching
  [`StockNames()`](https://msetool.openmse.com/reference/Names.md)) or
  by index. Default `NULL` (all stocks).

- probs:

  Numeric vector of length 2. Lower and upper quantiles of the
  across-simulation ribbon drawn when `Sim = NULL`. Default
  `c(0.05, 0.95)`.

## Value

A `ggplot` object.

## Details

`PlotRecDevs()` plots the full log-recruitment-deviation timeseries as
one continuous series per stock. When `object` has more than one
simulation, the median is drawn with a `probs` quantile ribbon. A dashed
vertical line marks the historical/projection boundary (the first
projection year); a dotted vertical line marks the
initial-age-structure/historical boundary, when initial-age deviations
are present.

## See also

[`PlotSRR()`](https://msetool.openmse.com/reference/PlotSRR.md),
[`PlotSRRCurve()`](https://msetool.openmse.com/reference/PlotSRR.md),
[`GenRecDevs()`](https://msetool.openmse.com/reference/GenRecDevs.md),
[srr](https://msetool.openmse.com/reference/srr-class.md)
