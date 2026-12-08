# MP Start Year for OM Objects

Access or replace the `MPStartYear` slot of an
[om](https://msetool.openmse.com/reference/om-class.md) object: the
first calendar year in which MPs are called during projection. Also
accepts [hist](https://msetool.openmse.com/reference/hist-class.md) and
[mse](https://msetool.openmse.com/reference/mse-class.md) objects,
extracting the embedded `OM` slot transparently.

## Usage

``` r
MPStartYear(x)

MPStartYear(x) <- value
```

## Arguments

- x:

  An [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- value:

  Replacement value; a single calendar year after `CurrentYear`, or
  `NULL`.

## Value

- `MPStartYear()` returns the value of the `MPStartYear` slot.

- `MPStartYear<-()` returns `x` with the `MPStartYear` slot updated.

## Details

`MPStartYear = NULL` (the default) calls MPs from the first projection
year (`CurrentYear + 1`).

When the historical period ends before MPs will actually be applied
(e.g. the OM is conditioned on data to 2024 but MPs will not be
implemented until 2028), set `MPStartYear` to the first calendar year
MPs should run. Projection years before `MPStartYear` are "interim"
years:

- the MP is not called, and the TAC or Effort is instead taken from
  [`InterimAdvice()`](https://msetool.openmse.com/reference/InterimAdvice.md),
  which must then be supplied for every interim year;

- implementation error (`Imp`) is not applied;

- the OM still simulates the fishery and generates data for those years,
  so the MP's first call at `MPStartYear` sees data from the interim
  period (subject to
  [`DataLag()`](https://msetool.openmse.com/reference/DataLag.md)).

`MPStartYear` is the first management year; later management years
follow every
[`Interval()`](https://msetool.openmse.com/reference/Interval.md) years
from it. Performance metrics exclude interim years (see
[`PM()`](https://msetool.openmse.com/reference/PM.md)).

## See also

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  constructor, [om](https://msetool.openmse.com/reference/om-class.md)
  for the class definition.

- [`InterimAdvice()`](https://msetool.openmse.com/reference/InterimAdvice.md)
  for the TAC/Effort used in interim years.

- [`Interval()`](https://msetool.openmse.com/reference/Interval.md),
  [`DataLag()`](https://msetool.openmse.com/reference/DataLag.md) for
  the other slots controlling the management timeline.

- [`ManagementScheduleTable()`](https://msetool.openmse.com/reference/ManagementScheduleTable.md)
  for previewing the resulting schedule.

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  accessors of the other `OM` slots.

openMSE Technical Manual: [Implementing Management
Advice](https://docs.openmse.com/concept-advice-implementation.html),
[Management Intervals and Interim
Years](https://docs.openmse.com/tech-advice-implementation.html#sec-tech-advice-intervals)

Other om:
[`CatchFrac()`](https://msetool.openmse.com/reference/FleetAllocation.md),
[`ComplexOM`](https://msetool.openmse.com/reference/ComplexOM.md),
[`Complexes()`](https://msetool.openmse.com/reference/Complexes.md),
[`DataLag()`](https://msetool.openmse.com/reference/DataLag.md),
[`EffortAllocation()`](https://msetool.openmse.com/reference/EffortAllocation.md),
[`Herm()`](https://msetool.openmse.com/reference/Herm.md),
[`HermOM`](https://msetool.openmse.com/reference/HermOM.md),
[`HistoricalWeight()`](https://msetool.openmse.com/reference/SeasonalAllocation.md),
[`InterimAdvice()`](https://msetool.openmse.com/reference/InterimAdvice.md),
[`Interval()`](https://msetool.openmse.com/reference/Interval.md),
[`MultiStockOM`](https://msetool.openmse.com/reference/MultiStockOM.md),
[`OM()`](https://msetool.openmse.com/reference/OM.md),
[`OMControl`](https://msetool.openmse.com/reference/OMControl.md),
[`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md),
[`SeasonalSpatialOM`](https://msetool.openmse.com/reference/SeasonalSpatialOM.md),
[`SingleStockOM`](https://msetool.openmse.com/reference/SingleStockOM.md),
[`StockTargeting()`](https://msetool.openmse.com/reference/StockTargeting.md),
[`TwoFleetOM`](https://msetool.openmse.com/reference/TwoFleetOM.md),
[`om-class`](https://msetool.openmse.com/reference/om-class.md),
[`stocktransition-class`](https://msetool.openmse.com/reference/stocktransition-class.md)

## Examples

``` r
om <- OM(CurrentYear = 2023, MPStartYear = 2028)
MPStartYear(om)
#> [1] 2028
InterimAdvice(om) <- data.frame(Year = 2024:2027, Type = "TAC", Mean = 1000)
ManagementScheduleTable(om)
#> | Implementation Year | Calculation Year | Management Year? | TAC decision | DataYear used |
#> |---|---|---|---|---|
#> | 2028 | 2027 | Yes | Calculated in 2027, implemented 2028 | 2027 |
#> | 2029 | 2028 | Yes | Calculated in 2028, implemented 2029 | 2028 |
#> | 2030 | 2029 | Yes | Calculated in 2029, implemented 2030 | 2029 |
```
