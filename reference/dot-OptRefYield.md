# Optimize Reference Yield for a Single Simulation

Internal helper function called by
[`.CalcRefYield()`](https://msetool.openmse.com/reference/calc-ref-yield.md)
to optimize fishing effort for a single simulation replicate.

## Usage

``` r
.OptRefYield(
  logScalar,
  Proj,
  sim,
  HistYears,
  ProjYears,
  ProjYearInd,
  nFleet,
  Units,
  type,
  baseEffort,
  debug = 0,
  opt = 1
)
```

## Arguments

- logScalar:

  Numeric scalar applied to scale historical effort

- Proj:

  `hist` class object containing historical fishery dynamics

- HistYears:

  Numeric vector of historical years

- ProjYears:

  Numeric vector of projection years

- nFleet:

  Integer number of fleets

- Units:

  Character; either `Biomass` or `Number`

- type:

  Character; either `Landings` or `Removals`

- opt:

  Integer; if 1, return objective for optimization; if 2, return yields

## Value

Numeric; either negative sum of mean yields (opt=1) or vector of mean
yields per stock (opt=2)

## Details

Scales historical effort by a log scalar, projects forward, calculates
total yield (summed over age, fleet, and area), and returns either the
negative objective function for optimization or the mean yield per
stock.
