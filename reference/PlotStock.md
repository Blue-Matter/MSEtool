# Plot All Biological Schedules for a Stock

Runs every stock-related `Plot*()` function against a bare
[stock](https://msetool.openmse.com/reference/stock-class.md) object:
[`PlotLength()`](https://msetool.openmse.com/reference/PlotLength.md),
[`PlotWeight()`](https://msetool.openmse.com/reference/PlotWeight.md),
[`PlotMaturity()`](https://msetool.openmse.com/reference/PlotMaturity.md),
[`PlotNaturalMortality()`](https://msetool.openmse.com/reference/PlotNaturalMortality.md),
[`PlotFecundity()`](https://msetool.openmse.com/reference/PlotFecundity.md)
(each combining the age-based curve with any additional plot available
for that schedule – a length-based curve, an age-size key – see their
own docs),
[`PlotSpatial()`](https://msetool.openmse.com/reference/PlotSpatial.md)
(when the stock has more than one area),
[`PlotDepletion()`](https://msetool.openmse.com/reference/PlotDepletion.md),
and [`PlotSRR()`](https://msetool.openmse.com/reference/PlotSRR.md).

## Usage

``` r
PlotStock(
  Stock,
  Stocks = NULL,
  nYear = NULL,
  pYear = NULL,
  CurrentYear = NULL,
  nSim = 5,
  Seasons = 1,
  ALK = TRUE,
  AWK = TRUE,
  seed = 102,
  force = FALSE,
  CalcAtLength = FALSE,
  silent = FALSE
)

# S4 method for class 'stock,ANY'
plot(x, y, ...)
```

## Arguments

- Stock:

  A [`Stock()`](https://msetool.openmse.com/reference/Stock.md) object
  (populated or not), or an
  [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object – in
  which case the plots are built from the single stock it resolves to
  (see `Stocks`), already populated as part of that object.

- Stocks:

  Character or numeric vector. Selects which stock to plot when `Stock`
  is an
  [om](https://msetool.openmse.com/reference/om-class.md)/[hist](https://msetool.openmse.com/reference/hist-class.md)/[mse](https://msetool.openmse.com/reference/mse-class.md)
  object with more than one, either by name (matching
  [`StockNames()`](https://msetool.openmse.com/reference/Names.md)) or
  by index; must resolve to exactly one stock. Ignored for a bare
  [`Stock()`](https://msetool.openmse.com/reference/Stock.md) object.

- nYear, pYear, CurrentYear, nSim, Seasons, ALK, AWK, seed, force,
  CalcAtLength:

  Passed to
  [`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md);
  same arguments, same defaults, except `nYear`/`pYear` also accept
  `NULL` in which case defaults `nYear = 20` and `pYear = 0` are used.
  An already-populated bare `Stock` is plotted as-is (with whatever
  `nYear`/`pYear`/`nSim` it already has) unless `nYear`, `pYear`,
  `CurrentYear`, or `force` is explicitly set, in which case it's
  re-populated with these values.

- silent:

  Logical. If `TRUE`, the returned list doesn't announce what it
  contains when printed at the console (see
  [`print.PlotStockList()`](https://msetool.openmse.com/reference/print.PlotStockList.md)).
  Default `FALSE`.

- x:

  A [stock](https://msetool.openmse.com/reference/stock-class.md)
  object.

- y:

  Unused.

- ...:

  Additional arguments passed to `PlotStock()`.

## Value

A named list of `ggplot`/`patchwork` objects: `Length`, `Weight`,
`Maturity`, `NaturalMortality`, `Fecundity` (each a `patchwork` when
more than one plot is available for that schedule, otherwise a plain
`ggplot`), `Spatial` (omitted for a single-area stock), `Depletion`,
`SRR`.

## See also

[`Stock()`](https://msetool.openmse.com/reference/Stock.md),
[`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md),
[`PlotSRR()`](https://msetool.openmse.com/reference/PlotSRR.md),
[`PlotALK()`](https://msetool.openmse.com/reference/PlotALK.md),
[`PlotAWK()`](https://msetool.openmse.com/reference/PlotAWK.md),
[`PlotDepletion()`](https://msetool.openmse.com/reference/PlotDepletion.md)
