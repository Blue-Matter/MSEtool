# Plot the Age-Length Key

Heatmap of a stock's age-length key (`Length@ALK`; see
[`ALK()`](https://msetool.openmse.com/reference/Length.md)); the
probability of belonging to each length class given age.

## Usage

``` r
PlotALK(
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

  Logical. `TRUE` (default) labels the age/length axes with the stock's
  `Ages@Units`/`Length@Units` when set and agrees across every plotted
  stock. `FALSE` suppresses unit labeling.

## Value

A `ggplot` object, or `NULL` invisibly if no stock has a populated
`ALK`.

## Details

Only one calendar year is shown by default (the last available); pass
`Years` for more. When `object` has more than one simulation, the
probability shown at each age/length cell is the mean across simulations
before that age's probabilities are rescaled (see below).

When `object` has more than one stock, each gets its own panel
(`patchwork`-combined).

Returns `NULL` invisibly, with an informational message, when a stock's
`Length@CVatAge` isn't set – `ALK` is only populated when it is (see
[`Length()`](https://msetool.openmse.com/reference/Length.md)).

## See also

[`PlotLength()`](https://msetool.openmse.com/reference/PlotLength.md),
[`ALK()`](https://msetool.openmse.com/reference/Length.md),
[`CalcAgeSizeKey()`](https://msetool.openmse.com/reference/CalcAgeSizeKey.md),
[`Length()`](https://msetool.openmse.com/reference/Length.md)
