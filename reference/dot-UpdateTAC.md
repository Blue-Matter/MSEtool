# Update effort to achieve TAC across all simulations

Update effort to achieve TAC across all simulations

## Usage

``` r
.UpdateTAC(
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

  Character vector of stock names (unused here, kept for consistent
  `update_funs` signature).

## Value

Updated `Proj` object.

## Details

For multi-complex `OM`s, the choke/targeting optimizer used to resolve
effort across complexes is tuned by `OM@Control$EffortOptim`, a named
list with elements:

- `lambda_scale`: `numeric(1)`, default `1`. Scales the penalty `lambda`
  on year-to-year change in a fleet's targeting mix, passed to
  [`.OptEffortChoke()`](https://msetool.openmse.com/reference/dot-OptEffortChoke.md).

- `n_recent`: `integer(1)`, default `5`. Number of recent *years* used
  to determine which complexes are currently active; converted to time
  steps (`n_recent * OM@Seasons`)

- `maxEval`: `integer(1)`, default `500`. Maximum solver evaluations
  passed to
  [`.OptEffortChoke()`](https://msetool.openmse.com/reference/dot-OptEffortChoke.md).
