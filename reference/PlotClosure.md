# Plot Spatial Closures

Heatmap of each fleet's spatio-temporal closure schedule
(`Fleet@Closure`);the proportion of simulations in which an area is
closed to fishing, by year. Areas that are open in every year for every
simulation contribute nothing to look at, so a stock/fleet with no
closures specified is silently omitted; if none has any, an
informational message is printed and `NULL` is returned invisibly.

## Usage

``` r
PlotClosure(object, Stock = NULL, byStock = NULL, Stocks = NULL, Years = NULL)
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

- byStock:

  Logical. Facet by stock? Default `NULL` facets automatically when
  `object` has more than one stock.

- Stocks:

  Character or numeric vector. Restrict the plot to specific stocks,
  either by name (matching
  [`StockNames()`](https://msetool.openmse.com/reference/Names.md)) or
  by index. Default `NULL` (all stocks).

- Years:

  Optional numeric vector, or `"all"`. Default `NULL` plots every
  available year.

## Value

A `ggplot` object, or `NULL` invisibly if no selected stock/fleet has
any closures specified.

## See also

[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md)
