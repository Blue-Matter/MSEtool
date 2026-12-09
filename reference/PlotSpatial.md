# Plot Spatial Structure

Visualizes the spatial structure of one or more stocks: the area-to-area
movement probability matrix (as a heatmap) and the equilibrium
(unfished) distribution of biomass across areas (as a bar chart), side
by side.

## Usage

``` r
PlotSpatial(object, Stocks = NULL, byStock = NULL, Age = NULL, Year = NULL)
```

## Arguments

- object:

  A [stock](https://msetool.openmse.com/reference/stock-class.md),
  [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- Stocks:

  Character or numeric vector restricting the plot to specific stocks,
  either by name (matching
  [`StockNames()`](https://msetool.openmse.com/reference/Names.md)) or
  by index. Default `NULL` includes every stock in `object`.

- byStock:

  Logical. Facet the panels by stock? Default `NULL` facets
  automatically when more than one selected stock has more than one
  area.

- Age:

  The age class at which to evaluate `Movement`/`UnfishedDist`, matched
  against the age dimension of those arrays. Default `NULL` uses each
  stock's first age class.

- Year:

  The calendar year at which to evaluate `Movement`/ `UnfishedDist`,
  matched against the year dimension of those arrays. Default `NULL`
  uses the last historical year.

## Value

A `patchwork` object combining the movement-matrix heatmap and the
equilibrium area-distribution bar chart. Invisibly returns `NULL` (with
a message) if no selected stock has more than one area.

## Details

Both panels are evaluated at a single age class and calendar year, since
the underlying `Movement` and `UnfishedDist` arrays can vary by age and
year; when they vary over either, the age class (in years) and year
shown are given in the subtitle. Simulation replicates are averaged.
Stocks with only one area have no spatial structure to show and are
skipped with a message.

## See also

[`Movement()`](https://msetool.openmse.com/reference/Spatial.md),
[`UnfishedDist()`](https://msetool.openmse.com/reference/Spatial.md),
[`Populate()`](https://msetool.openmse.com/reference/Populate.md)

## Examples

``` r
# \donttest{
PlotSpatial(SeasonalSpatialOM)
#> ℹ Stock "Example Seasonal Spatial Stock": plotting movement/distribution at Age = "0", Year = "2007" (override via `Age`/`Year`).

PlotSpatial(SeasonalSpatialOM, Stocks = 1, Age = 1)

# }

if (FALSE) { # \dontrun{
Hist <- Simulate(SeasonalSpatialOM)
PlotSpatial(Hist)
} # }
```
