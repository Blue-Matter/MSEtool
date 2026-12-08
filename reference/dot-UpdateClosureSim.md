# Update area closures for a single simulation

Applies closure advice to all future projection years for each complex,
updating both `Proj@OM@Fleet` and `Proj@Misc$Closure`. Skips a complex
when management is unchanged, closure is `NULL`, or the advice object is
not of class `"advice"`.

## Usage

``` r
.UpdateClosureSim(
  Proj,
  sim,
  Year,
  YearsProj,
  AdviceList,
  LastAdviceList,
  FleetNames,
  StockNames,
  Complexes,
  Areas,
  nSim
)
```

## Arguments

- Proj:

  A `Proj` object.

- sim:

  Integer. Simulation index.

- Year:

  Integer. Current projection year.

- YearsProj:

  Integer vector of projection years.

- AdviceList:

  List of `advice` objects for this simulation, one per complex.

- LastAdviceList:

  Same structure as `AdviceList` for the previous year.

- FleetNames:

  Character vector of fleet names.

- StockNames:

  Character vector of stock names.

- Complexes:

  List mapping complex indices to stock indices.

- Areas:

  Integer vector of area indices.

- nSim:

  Integer. Total number of simulations.

## Value

Updated `Proj` object.
