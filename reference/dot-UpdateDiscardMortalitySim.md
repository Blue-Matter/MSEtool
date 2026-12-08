# Update discard mortality for a single simulation

Populates discard mortality arrays from advice for all future projection
years, updating `Proj@OM@Fleet`. Skips a complex when management is
unchanged.

## Usage

``` r
.UpdateDiscardMortalitySim(
  Proj,
  sim,
  FutureYears,
  AdviceList,
  LastAdviceList,
  nFleet,
  nArea,
  FleetNames
)
```

## Arguments

- Proj:

  A `Proj` object.

- sim:

  Integer. Simulation index.

- FutureYears:

  Integer vector of years from current year to end of projection.

- AdviceList:

  List of `advice` objects for this simulation, one per complex.

- LastAdviceList:

  Same structure as `AdviceList` for the previous year.

- nFleet:

  Integer. Number of fleets.

- nArea:

  Integer. Number of areas.

- FleetNames:

  Character vector of fleet names.

## Value

Updated `Proj` object.
