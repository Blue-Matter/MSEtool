# Update selectivity or retention across all simulations

Expands selectivity/retention arrays for future projection years then
delegates per-simulation updates to
[`.UpdateSelectivitySim()`](https://msetool.openmse.com/reference/dot-UpdateSelectivitySim.md).

## Usage

``` r
.UpdateSelectivity(
  Proj,
  Year,
  AdviceSimList,
  LastAdviceSimList,
  YearsHist,
  YearsProj,
  Areas,
  FleetNames,
  StockNames,
  EverySeason = FALSE,
  type = c("Selectivity", "Retention")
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

  Character vector of stock names.

- type:

  One of `"Selectivity"` or `"Retention"`.

## Value

Updated `Proj` object.
