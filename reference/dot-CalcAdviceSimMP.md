# Calculate MP Advice for a Single Simulation

Runs a management procedure (MP) for a single simulation across all
stocks/complexes and returns a list of `Advice` objects.

## Usage

``` r
.CalcAdviceSimMP(
  sim,
  MPName,
  MPfunction,
  DataList,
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

- sim:

  Simulation index (integer) identifying which simulation to run.

- MPName:

  Name of the management procedure (MP).

- MPfunction:

  Function object corresponding to `MPName`.

- DataList:

  List of stock/complex data objects for this simulation.

- Year:

  Numeric year for which advice is calculated.

- Proj:

  Projection object containing OM and control settings.

- YearsProj:

  Numeric vector of projected years (default = `YearsProj` from parent
  scope).

- Interval:

  Numeric management interval (years), or `NULL`.

  Each `Data` object passed to the MP has `Data@Misc$MPName`,
  `Data@Misc$StockName`, `Data@Misc$AdviceYear` (the time step the
  advice is first applied in), `Data@Misc$FirstAdvice` (`TRUE` on the
  MP's first call of the projection) and `Data@Misc$Interval` set.

  `Data@Misc$DataOM` is populated with the `hist` slots resolved for the
  MP from `OM@Control$DataOM` and the MP's `DataOM` attribute; see
  [OMControl](https://msetool.openmse.com/reference/OMControl.md).

## Value

A named list of `Advice` objects for each stock/complex.
