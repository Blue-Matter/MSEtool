# Update fishing effort across all simulations

Loops over simulations and delegates to
[`.UpdateEffortSim()`](https://msetool.openmse.com/reference/dot-UpdateEffortSim.md).

## Usage

``` r
.UpdateEffort(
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

  Character vector of stock names. Used to (re)optimise stock-specific
  targeting weights for multi-stock OMs - see
  [`.OptTargetingMultiStock()`](https://msetool.openmse.com/reference/dot-OptTargetingMultiStock.md).

## Value

Updated `Proj` object.

## Details

For multi-stock/multi-complex `OM`s, the choke/targeting optimizer used
to (re)optimise stock-specific targeting weights is tuned by
`OM@Control$EffortOptim`. See
[`.UpdateTAC()`](https://msetool.openmse.com/reference/dot-UpdateTAC.md)
for the recognized elements (`lambda_scale`, `n_recent`, `maxEval`).
