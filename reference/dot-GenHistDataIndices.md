# Generate Historical Index Data

Internal function to generate simulated historical index data (`CPUE` or
`Survey`) when real observations are not available.

## Usage

``` r
.GenHistDataIndices(
  sim,
  Data,
  Hist,
  HistYears,
  i,
  stocks,
  StockNames,
  nArea,
  defaultCV = .DefaultDataCV(Hist, type),
  type = c("CPUE", "Survey")
)
```

## Arguments

- sim:

  Integer index of the simulation replicate to extract

- Data:

  Fishery data object to populate

- Hist:

  Operating model history object

- HistYears:

  Numeric vector of historical years

- i:

  Integer index of observed data set

- stocks:

  Integer vector of stock indices in the complex

- StockNames:

  Character vector of stock names

- nArea:

  Integer number of spatial areas

- defaultCV:

  Numeric default coefficient of variation applied when neither real
  data nor the
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md)
  `DataCV` provide one. Default `SimControl(DataCV)`.

- type:

  Character, either `CPUE` or `Survey`

## Value

An object of class `indicesdata` containing simulated historical index
values and CVs

## Details

Uses conditioned observation objects to apply selectivity, efficiency,
and observation error to simulated population numbers or biomass,
aggregated over age, area, and stocks.

Supports indices in number, biomass, or recruitment units, applies
fleet-specific selectivity-at-age, and standardizes generated indices to
mean 1.

If no observation structure is defined at all, the existing data are
returned unchanged. Otherwise, generation happens per fleet.
