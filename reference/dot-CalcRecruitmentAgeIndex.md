# Calculate Recruitment Age Index for One or All Stocks

Returns the recruitment lag (in time steps) for each stock in an `om` or
`hist` class object: `SRR@SpawnLag` when set, otherwise the number of
time steps from spawning to the youngest age class. The first `lag` time
steps of age-0 numbers are filled from the initial conditions.

## Usage

``` r
.CalcRecruitmentAgeIndex(OM, st = NULL)
```

## Arguments

- OM:

  An `om` or `hist` class object.

- st:

  Integer or `NULL`. If provided, returns the recruitment lag for stock
  `st` only. Default: `NULL` (all stocks).

## Value

If `st` is provided, a single integer. Otherwise, an array of
recruitment lags with a `Stock` dimension.
