# Calculate MP Advice for a Single Simulation, `mmp`-Class MPs

Runs an `mmp`-class management procedure for a single simulation. Unlike
[`.CalcAdviceSimMP()`](https://msetool.openmse.com/reference/dot-CalcAdviceSimMP.md),
the MP function is called once, with `Data` objects for every
stock/complex passed together as `DataList`, so the MP can coordinate
advice across stocks (e.g. an aggregate bag limit).

## Usage

``` r
.CalcAdviceSimMMP(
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

A list with elements `AdviceList` (a named list of `Advice` objects, one
per stock/complex) and `AggBagLimit` (a list of `aggbaglimit` objects,
or `NULL`).

## Details

The MP function must return either:

- a bare named list of `Advice` objects (one per stock/complex, same
  names as `DataList`) - i.e. everything an ordinary MP could express,
  just computed jointly; or

- `list(Advice = <the same named list>, AggregateBagLimit = <a list of `AggregateBagLimit()` objects, or NULL>)`
  when at least one aggregate bag limit is being declared.
