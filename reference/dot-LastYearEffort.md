# Effort level and seasonal shape from the last complete historical year

Returns each fleet's mean and total effort over the last complete
historical year, and that year's seasonal shape normalised to a mean
of 1. For annual models the shape is a single 1 and `level` and `total`
are the final year's effort.

## Usage

``` r
.LastYearEffort(Proj, sim, nHistTS, nFleet, nSeason)
```

## Arguments

- Proj:

  A `Proj` object.

- sim:

  Integer. Simulation index.

- nHistTS:

  Integer. Number of historical time steps.

- nFleet:

  Integer. Number of fleets.

- nSeason:

  Integer. Seasons per year.

## Value

List with `level` and `total` (length `nFleet`) and `shape` (`nSeason` x
`nFleet`).
