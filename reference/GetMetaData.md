# Retrieve Operating Model Metadata

Extracts key metadata from an operating model (OM) object, including
number of simulations, stock-specific age classes, number of areas, and
stock names and fleet names

## Usage

``` r
GetMetaData(OM, Period = c("Historical", "Projection", "All"), Years = NULL)
```

## Arguments

- OM:

  An operating model object.

- Period:

  Character string specifying the model period. Must be one of
  `"Historical"`, `"Projection"`, or `"All"`. Default is `"All"`.

- Years:

  Optional vector of years to subset the OM. If `NULL`, all years for
  the specified period are returned.

## Value

A named list with the following elements:

- `nSim` — number of simulations in the OM

- `AgeClasses` — list of age classes for each stock

- `nAges` — list of the number of age classes for each stock

- `nAreas` — number of spatial areas (must be consistent across stocks)

- `StockNames` — character vector of stock names

- `Years` — vector of years for the specified period

- `Period` — resolved period argument

- `FleetNames` — character vector of fleet names (from the first stock)

## Examples

``` r
meta <- GetMetaData(SingleStockOM, Period = "Historical")
meta$nSim
#> [1] 8
meta$AgeClasses
#> $`Example Albacore Stock`
#>  [1]  0  1  2  3  4  5  6  7  8  9 10 11 12 13 14 15 16 17 18 19 20
#> 
```
