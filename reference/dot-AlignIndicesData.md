# Align and validate observed index data

Matches the rows of `Indices@Value` (and `Indices@CV`) to the model time
steps by row name, and checks that the per-index entries (`Units`,
`Timing`, `Ref`) have one value per index. Length-1 `Units` and `Timing`
are recycled to all indices.

## Usage

``` r
.AlignIndicesData(Indices, HistYears, ProjYears, Where = "Indices")
```

## Arguments

- Indices:

  An
  [indicesdata](https://msetool.openmse.com/reference/indicesdata-class.md)
  object with non-`NULL` `Value`.

- HistYears, ProjYears:

  Model time steps of the historical and projection periods.

- Where:

  Location of `Indices` in the OM, for error messages.

## Value

A list with `Indices` (rows covering the time steps from the first
historical year to the last observation, at least all historical years,
named by time step) and `Assumption` (a message when rows were matched
by position because `Value` has no row names, otherwise `NULL`).
