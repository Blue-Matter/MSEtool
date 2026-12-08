# Generate Projected Index Data for a Stock/Complex

Appends a new year of observed index data (`Value` and `CV`) to the
`CPUE` or `Survey` data object of every simulation for a given
stock/complex.

## Usage

``` r
.GenProjDataIndex(
  Proj,
  DataYear,
  YearsAll,
  i,
  stocks,
  StockNames,
  FleetNames,
  nSim,
  type = c("CPUE", "Survey")
)
```

## Arguments

- Proj:

  A `Hist` object used in the projection.

- DataYear:

  Numeric. The calendar year to generate data for.

- YearsAll:

  Numeric. All calendar years in the historical and projection years

- i:

  Integer. Stock/complex index.

- stocks:

  `integer`. Stock indices used to subset population arrays.

- StockNames:

  Character. Names of all stocks in the model.

- FleetNames:

  Character. Names of all fleets, used to match fleet-specific
  selectivity from `Proj@OM@Fleet`.

- nSim:

  Integer. Number of simulation replicates.

- type:

  Character. One of `"CPUE"` or `"Survey"`.

## Value

A list of length `nSim` of updated `CPUE` or `Survey` objects.

## Details

Simulated values are multiplied by `(1 + qInc / 100)^(DataYear - t_H)`,
where `t_H` is the last historical time step (of the original object for
a backtested one, see
[`Backtest()`](https://msetool.openmse.com/reference/Backtest.md)), when
the index's
[indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
`qInc` is set.

The existing objects are returned unchanged if the index data of
simulation 1 is empty or already contains `DataYear`. Index values
supplied for projection years in `OM@Data` are matched by index name and
used as-is; an index with no value for `DataYear` is simulated.
Otherwise, for each simulation, an index is not simulated if it has no
historical observations, or if the number of calendar years between its
last historical observation and the last historical year exceeds the
[indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
`MaxGap`.
