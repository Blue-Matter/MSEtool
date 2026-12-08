# Update area closures across all simulations

Loops over simulations and delegates to
[`.UpdateClosureSim()`](https://msetool.openmse.com/reference/dot-UpdateClosureSim.md).
Returns `Proj` unchanged when there is only one area.

## Usage

``` r
.UpdateClosure(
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

  Character vector of stock names.

## Value

Updated `Proj` object.
