# Update selectivity or retention for a single simulation

Populates selectivity/retention arrays from advice for all future
projection years, updating both `Proj@OM@Fleet` and the relevant
`Proj@Misc` lists. Skips a complex when management is unchanged or
advice is `NULL`.

## Usage

``` r
.UpdateSelectivitySim(
  Proj,
  sim,
  FutureYears,
  AdviceList,
  LastAdviceList,
  FleetNames,
  nFleet,
  Complexes,
  nArea,
  nSim,
  type = c("Selectivity", "Retention")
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

- FleetNames:

  Character vector of fleet names.

- nFleet:

  Integer. Number of fleets.

- Complexes:

  List mapping complex indices to stock indices.

- nArea:

  Integer. Number of areas.

- nSim:

  Integer. Total number of simulations.

- type:

  One of `"Selectivity"` or `"Retention"`.

## Value

Updated `Proj` object.

## Details

The advised arrays are applied in full; `Imp@Size@Compliance` is not
applied and a value other than `1` is recorded once in `Proj@Log`.
