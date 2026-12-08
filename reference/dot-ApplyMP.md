# Apply a Management Procedure if in a Management Year

Checks whether `Year` falls in a scheduled management year. If not, the
previous advice is carried forward unchanged. If so, the MP is applied
via
[`.CalcAdvice()`](https://msetool.openmse.com/reference/dot-CalcAdvice.md)
and a new nested list of `Advice` objects is returned.

## Usage

``` r
.ApplyMP(
  Year,
  ManagementYears,
  LastAdviceSimList,
  LastAggBagLimitSimList,
  MPName,
  MPfunction,
  DataSimList,
  Proj,
  YearsProj,
  mp,
  FleetNames,
  Areas,
  Interval = NULL
)
```

## Arguments

- Year:

  Integer. Current projection year.

- ManagementYears:

  Integer vector. Years in which the MP is applied, as computed by
  `.CalcManagementYears`.

- LastAdviceSimList:

  Nested list of `Advice` objects from the most recent management year.
  Returned unchanged in non-management years.

- LastAggBagLimitSimList:

  Nested list of `aggbaglimit` objects (one list per sim, possibly
  empty) from the most recent management year. Returned unchanged in
  non-management years.

- MPName:

  Character. Name of the management procedure.

- MPfunction:

  Function. The MP to apply; must accept a `Data` object and return an
  `Advice` object (or, for `mmp`-class MPs, a `DataList` and return an
  `AdviceList`/`AggregateBagLimit` structure - see
  [`.CalcAdviceSimMMP()`](https://msetool.openmse.com/reference/dot-CalcAdviceSimMMP.md)).

- DataSimList:

  Nested list of `Data` objects, one per sim and stock, trimmed to the
  current data year.

- Proj:

  `Hist` object containing the current operating model state.

- YearsProj:

  Integer vector. All projection years.

- mp:

  Integer. Index of the MP within the `MSE` object.

- FleetNames:

  Character vector. Fleet names.

- Areas:

  Integer vector. Area indices.

- Interval:

  Numeric. Management interval (years) resolved for this MP; passed to
  MPs as `Data@Misc$Interval`.

## Value

A list with elements `AdviceSimList` (nested list of `Advice` objects)
and `AggBagLimitSimList` (nested list of `aggbaglimit` objects) - either
newly computed by `.CalcAdvice` if `Year` is a management year, or both
carried forward unchanged otherwise.
