# Update discard mortality across all simulations

Expands discard mortality arrays to cover future projection years, then
delegates per-simulation updates to
[`.UpdateDiscardMortalitySim()`](https://msetool.openmse.com/reference/dot-UpdateDiscardMortalitySim.md).

## Usage

``` r
.UpdateDiscardMortality(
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

  Integer vector of historical years (unused here, kept for consistent
  `update_funs` signature).

- YearsProj:

  Integer vector of projection years.

- Areas:

  Integer vector of area indices.

- FleetNames:

  Character vector of fleet names.

- StockNames:

  Character vector of stock names (unused here, kept for consistent
  `update_funs` signature).

## Value

Updated `Proj` object.
