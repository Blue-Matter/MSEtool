# Management Interval for OM Objects

Access or replace the `Interval` slot of an
[om](https://msetool.openmse.com/reference/om-class.md) object: how
often, in years, an MP is called to produce new advice during
projection. Also accepts
[hist](https://msetool.openmse.com/reference/hist-class.md) and
[mse](https://msetool.openmse.com/reference/mse-class.md) objects,
extracting the embedded `OM` slot transparently.

## Usage

``` r
Interval(x)

Interval(x) <- value
```

## Arguments

- x:

  An [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- value:

  Replacement value; a positive numeric scalar, or a named numeric
  vector giving a per-MP interval.

## Value

- `Interval()` returns the value of the `Interval` slot. For an
  [mse](https://msetool.openmse.com/reference/mse-class.md) object it
  returns a named numeric vector of the interval (years) each MP was
  projected with.

- `Interval<-()` returns `x` with the `Interval` slot updated.

## Details

Use
[`ManagementScheduleTable()`](https://msetool.openmse.com/reference/ManagementScheduleTable.md)
to see which years are management years for a given OM.

`Interval` is always in years, regardless of `Seasons`: `Interval = 1`
calls the MP once a year, `Interval = 2` every second year, and so on.
The first management year is the first projection year, or `MPStartYear`
if it is set. In projection years that are not management years, the TAC
or Effort from the most recent management year carries forward
unchanged.

### Per-MP intervals

A named vector sets the interval by MP name, e.g. `c(MP1 = 1, MP2 = 4)`.
An unnamed element (e.g. `c(2, MP2 = 4)`) is the default for MPs not
named. For each MP, the interval is resolved in this order:

1.  The element of `Interval` named for the MP.

2.  `1 / Seasons` if the MP has `attr(mp, 'EverySeason') <- TRUE`.

3.  The MP's `attr(mp, 'Interval')`, if set.

4.  The unnamed element of `Interval`, or its first element.

### Seasonal OMs

For a seasonal OM (`Seasons > 1`), `Interval * Seasons` must be a whole
number of timesteps. MPs that must be called at every timestep (e.g.
because they return a season-specific value) should declare
`attr(mp, 'EverySeason') <- TRUE`, since `1 / Seasons` depends on the OM
the MP is run with. Advice set for a multi-season interval is split
across seasons by
[`SeasonalAllocation()`](https://msetool.openmse.com/reference/SeasonalAllocation.md).

## See also

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  constructor, [om](https://msetool.openmse.com/reference/om-class.md)
  for the class definition.

- [`MPStartYear()`](https://msetool.openmse.com/reference/MPStartYear.md),
  [`DataLag()`](https://msetool.openmse.com/reference/DataLag.md) for
  the other slots controlling the management timeline.

- [`ManagementScheduleTable()`](https://msetool.openmse.com/reference/ManagementScheduleTable.md)
  for previewing the resulting schedule.

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  accessors of the other `OM` slots.

openMSE Technical Manual: [Management Intervals and Interim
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
[`MPStartYear()`](https://msetool.openmse.com/reference/MPStartYear.md),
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
om <- OM(Interval = 2)
Interval(om)
#> [1] 2
Interval(om) <- c(3, MP2 = 1)

# Preview which years are management years
om <- OM(CurrentYear = 2026, Interval = 2)
ManagementScheduleTable(om)
#> | Implementation Year | Calculation Year | Management Year? | TAC decision | DataYear used |
#> |---|---|---|---|---|
#> | 2027 | 2026 | Yes | Calculated in 2026, implemented 2027 | 2026 |
#> | 2028 | 2027 | No | Carries forward 2027's TAC | — |
#> | 2029 | 2028 | Yes | Calculated in 2028, implemented 2029 | 2028 |
#> | 2030 | 2029 | No | Carries forward 2029's TAC | — |
#> | 2031 | 2030 | Yes | Calculated in 2030, implemented 2031 | 2030 |
```
