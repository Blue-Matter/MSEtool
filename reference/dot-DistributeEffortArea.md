# Distribute effort over areas and return relative area allocation

If `Advice@Effort` is a matrix of dimensions `[nFleet, nArea]`, computes
relative area allocations, stores them in `Distribution`, and collapses
`Advice@Effort` to a per-fleet total. Returns the advice unchanged when
effort is not a matrix or has only one dimension.

## Usage

``` r
.DistributeEffortArea(
  Proj,
  sim,
  TSIndex,
  Advice,
  nFleet,
  nArea,
  FleetNames,
  YearsHist,
  YearsProj
)
```

## Arguments

- Proj:

  A `Proj` object.

- sim:

  Integer. Simulation index.

- TSIndex:

  Integer. Time-step index of the current year in `AllYears`.

- Advice:

  An `advice` object.

- nFleet:

  Integer. Number of fleets.

- nArea:

  Integer. Number of areas.

## Value

A named list with elements `Distribution` (array or `NULL`) and `Advice`
(updated `advice` object).
