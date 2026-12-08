# Plot the Age-Weight Key

Heatmap of a stock's age-weight key (`Weight@AWK`; see
[`AWK()`](https://msetool.openmse.com/reference/Weight.md)); the
probability of belonging to each weight class given age.

## Usage

``` r
PlotAWK(
  object,
  Sim = NULL,
  byStock = NULL,
  Stocks = NULL,
  Years = NULL,
  units = TRUE
)
```

## Arguments

- object:

  A
  [stock](https://msetool.openmse.com/reference/stock-class.md)/[om](https://msetool.openmse.com/reference/om-class.md)/[hist](https://msetool.openmse.com/reference/hist-class.md)/[mse](https://msetool.openmse.com/reference/mse-class.md)
  object.

- Sim:

  Integer or `NULL` (default). Which simulation replicate to plot.
  `NULL` averages across all simulations.

- byStock:

  Unused (present for signature consistency with the other `Plot*()`
  functions).

- Stocks:

  Character or numeric vector. Restrict the plot to specific stocks,
  either by name (matching
  [`StockNames()`](https://msetool.openmse.com/reference/Names.md)) or
  by index. Default `NULL` (all stocks).

- Years:

  Optional numeric vector, or `"all"`. Default `NULL`: the last
  available calendar year only. `"all"` facets by every available year.

- units:

  Logical. `TRUE` (default) labels the age/weight axes with the stock's
  `Ages@Units`/`Weight@Units` when set and agrees across every plotted
  stock. `FALSE` suppresses unit labeling.

## Value

A `ggplot` object, or `NULL` invisibly if no stock has a populated
`AWK`.

## Details

Only one calendar year is shown by default (the last available); pass
`Years` for more. When `object` has more than one simulation, the
probability shown at each age/weight cell is the mean across simulations
before that age's probabilities are rescaled (see below).

Color is rescaled within each age class (its own max -\> darkest color,
`0` -\> white); no color legend is shown.

When `object` has more than one stock, each gets its own panel
(`patchwork`-combined).

Returns `NULL` invisibly when a stock's `Weight@CVatAge` isn't set –
`AWK` is only populated when it is (see
[`Weight()`](https://msetool.openmse.com/reference/Weight.md)).

## See also

[`PlotWeight()`](https://msetool.openmse.com/reference/PlotWeight.md),
[`AWK()`](https://msetool.openmse.com/reference/Weight.md),
[`CalcAgeSizeKey()`](https://msetool.openmse.com/reference/CalcAgeSizeKey.md),
[`Weight()`](https://msetool.openmse.com/reference/Weight.md)
