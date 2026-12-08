# Plot Catchability

Plots each fleet's catchability trend (`Fleet@Catchability@Efficiency`)
over time. For a
[hist](https://msetool.openmse.com/reference/hist-class.md)/[mse](https://msetool.openmse.com/reference/mse-class.md)
`object` this already reflects any depletion-driven optimization applied
to the historical period (see
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)) –
there's no separate specified-vs-realized distinction the way there is
for [`Effort()`](https://msetool.openmse.com/reference/Effort.md).

## Usage

``` r
PlotCatchability(
  object,
  Stock = NULL,
  byStock = FALSE,
  byFleet = NULL,
  Stocks = NULL,
  Years = NULL,
  probs = c(0.05, 0.95),
  nsim = 0
)
```

## Arguments

- object:

  A [fleet](https://msetool.openmse.com/reference/fleet-class.md)
  object, or an [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- Stock:

  A [stock](https://msetool.openmse.com/reference/stock-class.md) object
  supplying the biology needed to populate a bare
  [fleet](https://msetool.openmse.com/reference/fleet-class.md)
  `object`. Ignored otherwise. Default `NULL` uses an example stock,
  with a message noting this.

- byStock, byFleet:

  `TRUE` facets by stock/fleet; `FALSE` draws each as its own colored
  line. `byStock` defaults to `FALSE`; `byFleet` defaults to `NULL`,
  which facets when `object` has more than one fleet.

- Stocks:

  Character or numeric vector. Restrict the plot to specific stocks,
  either by name (matching
  [`StockNames()`](https://msetool.openmse.com/reference/Names.md)) or
  by index. Default `NULL` (all stocks).

- Years:

  Optional numeric vector, or `"all"`. Default `NULL` plots every
  available year.

- probs:

  Numeric vector of length 2. Lower and upper quantiles of the
  across-simulation ribbon. Default `c(0.05, 0.95)`.

- nsim:

  Integer. Number of individual simulation trajectories to overlay as
  thin lines, in addition to the median/ribbon. Default `0`.

## Value

A `ggplot` object.

## See also

[`Catchability()`](https://msetool.openmse.com/reference/Catchability.md),
[`PlotEffort()`](https://msetool.openmse.com/reference/PlotEffort.md),
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md)
