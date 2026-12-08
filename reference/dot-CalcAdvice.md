# Calculate MP Advice for All Simulations

Runs a management procedure (`MP`) across all simulations in
`DataSimList` and returns a nested list of `Advice` objects for each
simulation and stock/complex.

## Usage

``` r
.CalcAdvice(
  MPName,
  MPfunction,
  DataSimList,
  Year,
  Proj,
  YearsProj,
  mp,
  FleetNames,
  Areas,
  Interval = NULL
)
```

## Arguments

- MPName:

  Name of the management procedure (MP) to run.

- MPfunction:

  MP Function, taken from `MSE@MPS[[MPName]]`

- DataSimList:

  Nested list of `Data` objects length nSim, then length nStock/nComplex

- Year:

  Numeric year for which advice is calculated.

- Proj:

  `Hist` object containing population dynamics up to `Year`-1

- YearsProj:

  Numeric vector of projected years

- Interval:

  Numeric management interval (years), or `NULL`.

## Value

A list with elements `AdviceSimList` (a list of length
`length(DataSimList)`, each element a named list of `Advice` objects for
the stocks/complexes), `AggBagLimitSimList` (a list of the same length,
each element a list of `aggbaglimit` objects returned by an `mmp`-class
MP, or `NULL`) and `DebugSimList` (a list of the same length, each
element the debug records of the failed MP calls of that sim, see
[`.SplitMPDebug()`](https://msetool.openmse.com/reference/dot-SplitMPDebug.md)).
