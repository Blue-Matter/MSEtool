# Subset an object by simulation, year, age, MP, and/or fleet

Recursively subsets an object along the `Sim`, `Year`, `Age`, `MP`,
and/or `Fleet` & `Stock` dimensions. The function operates on
arbitrarily nested structures including S4 objects, lists, arrays, and
named numeric vectors.

## Usage

``` r
Subset(
  object,
  Sims = NULL,
  Years = NULL,
  Ages = NULL,
  MPs = NULL,
  Fleets = NULL,
  Stocks = NULL,
  Impute = TRUE
)
```

## Arguments

- object:

  An object to be subset. Supported types include:

  - S4 objects (all slots are recursively subset)

  - Lists (including `StockList`, `FleetList`, etc.)

  - Arrays with a `Sim`, `Year`, `Age`, `MP`, and/or `Fleet` dimension

  - Named numeric vectors (for `Sim` and `Age` dimensions)

  - Data frames with a `Sim` column

- Sims:

  Numeric vector of simulation indices to retain, in the order they are
  returned. `NULL` skips. An `om` is populated with
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md)
  before it is subset. Subsetting an `om`, `hist`, or `mse` object
  records the original simulation numbers, so projections of the subset
  reproduce those simulations of the full object.

- Years:

  Numeric vector of calendar years to retain. `NULL` skips. An `om` or
  `hist` subset by `Years` keeps the years of its operating model, so it
  can be summarised and plotted but not simulated or projected.
  Historical values are not imputed for years after the historical
  period.

- Ages:

  Numeric vector of age classes to retain. `NULL` skips.

- MPs:

  Integer or character vector of MPs to retain. `NULL` skips. Retained
  MPs keep their order in the object.

- Fleets:

  Character vector of fleets to retain. `NULL` skips.

- Stocks:

  Character vector of stock names, or numeric vector of stock indices,
  to retain. For `om`, `hist`, and `mse` objects the retained stocks
  must form whole complexes. `NULL` skips.

- Impute:

  Logical; only relevant when subsetting by `Years`. If `TRUE`
  (default), years not present in the object are imputed from the
  nearest available past year. If `FALSE`, years earlier than the
  earliest available year are dropped rather than imputed.

## Value

An object of the same class as `object`, subset according to the
supplied dimension arguments.

## Details

Subsetting is applied sequentially when multiple dimensions are
supplied, allowing consistent extraction across simulations, years, and
age classes in a single call.

In the `Misc` slots, the records MSEtool writes (MP advice, TAC
attainment, and changes to selectivity, retention, and discard
mortality) are subset along every dimension. Other `Misc` content,
including `Advice@Misc` set by an MP, is subset only by `Sims` and
`Stocks`.

## Examples

``` r
nSim(SingleStockOM) <- 10
OM <- Populate(SingleStockOM)
#> ✔ Populated OM [718ms]

# Subset Sims and Years
RecDevs <- OM |>
  Stock(1) |>
  SRR() |>
  RecDevHist()

Subset(RecDevs, Sims=1:2, Years = 1997:2000)
#>    Year
#> Sim
#>   1
#>   2


# Subset Ages
MeanLength <- OM |>
  Stock(1) |>
  Length() |>
  MeanAtAge()

Subset(MeanLength, Sim=1:2, Ages=0:3)
#> , , Year = 2007
#> 
#>    Age
#> Sim        0        1        2        3
#>   1 28.85698 44.46261 57.49149 68.36910
#>   2 28.11473 43.37738 56.13745 66.80526
#> 



```
