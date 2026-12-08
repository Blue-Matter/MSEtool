# Apply bag-limit regulations across all simulations

Applies bag limits for simulations without a TAC this time step. Where a
TAC applies, the bag limit is solved inside the TAC solve
(`.UpdateTACSim()`), so the TAC is caught given the bag-limited
retention and fishing time.

## Usage

``` r
.UpdateBagLimit(
  Proj,
  Year,
  AdviceSimList,
  LastAdviceSimList,
  YearsHist,
  YearsProj,
  Areas,
  FleetNames,
  StockNames,
  EverySeason = FALSE
)
```

## Arguments

- Proj:

  A `Proj` object.

- Year:

  Integer. Current projection year.

- AdviceSimList:

  Nested list of `advice` objects, indexed by sim then complex.

- LastAdviceSimList:

  Same structure as `AdviceSimList` for the previous year.

- YearsHist:

  Integer vector of historical years.

- YearsProj:

  Integer vector of projection years.

- Areas:

  Integer vector of area indices.

- FleetNames:

  Character vector of fleet names.

- StockNames:

  Character vector of stock names.

## Value

Updated `Proj` object.
