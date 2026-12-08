# Data Lag for OM Objects

Access or replace the `DataLag` slot of an
[om](https://msetool.openmse.com/reference/om-class.md) object: the
number of additional whole years that the `Data` seen by an MP is lagged
behind the timestep at which its advice takes effect. Also accepts
[hist](https://msetool.openmse.com/reference/hist-class.md) and
[mse](https://msetool.openmse.com/reference/mse-class.md) objects,
extracting the embedded `OM` slot transparently.

## Usage

``` r
DataLag(x)

DataLag(x) <- value
```

## Arguments

- x:

  An [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- value:

  Replacement value; a non-negative integer, in years.

## Value

- `DataLag()` returns the value of the `DataLag` slot.

- `DataLag<-()` returns `x` with the `DataLag` slot updated.

## Details

Use
[`ManagementScheduleTable()`](https://msetool.openmse.com/reference/ManagementScheduleTable.md)
to see which data year is used at each management year for a given OM.

In a real fishery, management advice is never based on fully up to date
data. Even without any extra delay, an MP can only ever see data through
the timestep immediately before the one at which its advice takes
effect, since a timestep's data cannot be complete until that timestep
has ended. `DataLag` adds a further, deliberate delay on top of that
unavoidable one-timestep gap: `DataLag = 0` is that minimum unavoidable
gap, and each extra year of `DataLag` pushes the data the MP sees one
further whole year into the past.

### Management years and when advice takes effect

A "management year" is a projection year in which the MP is actually
called to produce new advice. Which years are management years is
controlled by `Interval`: with `Interval = 1` every projection year is a
management year, with `Interval = 2` every second year is, and so on. In
a year that is not a management year, the TAC or Effort from the most
recent management year simply carries forward unchanged. Whatever advice
is produced for a management year takes effect starting in that same
calendar year, not the year after. Before `MPStartYear` (if it is set),
the MP is not called at all; advice instead comes from `InterimAdvice`.

### Which data year the MP sees

The MP is given data up to and including the timestep immediately before
the current management timestep, shifted back by a further `DataLag`
whole years. This applies uniformly from the very first management year
onward, reaching back into the operating model's historical data if
needed, and it does not depend on `Interval`: the one-timestep minimum
gap is always relative to the single timestep before the current
management timestep, not to whenever the MP was previously called.

For an annual OM (`Seasons = 1`), a timestep is a calendar year, so this
is simply: with a last historical year of 2026, `MPStartYear = NULL` (so
MPs start in 2027), `Interval = 1`, and `DataLag = 1`, the very first
management year (2027) is based on data up to 2025 (2026 is the year
immediately before 2027, and shifting that back one further year for the
lag lands on 2025).

If `MPStartYear` is set, the years before it are "interim" years in
which
[`InterimAdvice()`](https://msetool.openmse.com/reference/InterimAdvice.md)
is used instead of the MP, but the operating model still simulates real
catch and effort for those years and records data for them (f they are
missing in the OM Data). Once the MP starts being called at
`MPStartYear`, `DataLag` counts back from the timestep before that
management year in exactly the same way, reaching into the interim
period's data rather than treating the operating model's original
historical period as the most recent data available.

### Seasonal OMs

For a seasonal OM (`Seasons > 1`), `DataLag` is still always specified
in whole years; internally it is converted to `DataLag * Seasons`
timesteps. For example, in a quarterly OM (`Seasons = 4`), a management
timestep of quarter 1, 2028 with `DataLag = 1` uses data up to quarter
4, 2026 (quarter 4, 2027 is the timestep immediately before quarter 1,
2028, and shifting that back one further year lands on quarter 4, 2026).

### Per-MP override

An MP can declare `attr(mp, 'DataLag') <- value` to use that lag in
place of the OM's `DataLag`. The status-quo MPs
[`CurrentCatch()`](https://msetool.openmse.com/reference/ExampleMPs.md),
[`CurrentLandings()`](https://msetool.openmse.com/reference/ExampleMPs.md),
and
[`AverageCatch()`](https://msetool.openmse.com/reference/ExampleMPs.md)
set it to `0`.

`DataLag` combines with `Interval` and `MPStartYear` to determine the
full management timeline.
[`ManagementScheduleTable()`](https://msetool.openmse.com/reference/ManagementScheduleTable.md)
shows, for a given OM, which years are management years and which data
year `DataLag` calls for at each one.

## See also

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  constructor, [om](https://msetool.openmse.com/reference/om-class.md)
  for the class definition.

- [`ManagementScheduleTable()`](https://msetool.openmse.com/reference/ManagementScheduleTable.md)
  for previewing the resulting data/management year schedule.

- [`Interval()`](https://msetool.openmse.com/reference/Interval.md),
  [`MPStartYear()`](https://msetool.openmse.com/reference/MPStartYear.md)
  for the other slots controlling the management timeline.

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  accessors of the other `OM` slots.

openMSE Technical Manual: [Management Intervals and Interim
Years](https://docs.openmse.com/tech-advice-implementation.html#sec-tech-advice-intervals),
[Data Passed to the
MP](https://docs.openmse.com/tech-advice-implementation.html#sec-tech-advice-datayear)

Other om:
[`CatchFrac()`](https://msetool.openmse.com/reference/FleetAllocation.md),
[`ComplexOM`](https://msetool.openmse.com/reference/ComplexOM.md),
[`Complexes()`](https://msetool.openmse.com/reference/Complexes.md),
[`EffortAllocation()`](https://msetool.openmse.com/reference/EffortAllocation.md),
[`Herm()`](https://msetool.openmse.com/reference/Herm.md),
[`HermOM`](https://msetool.openmse.com/reference/HermOM.md),
[`HistoricalWeight()`](https://msetool.openmse.com/reference/SeasonalAllocation.md),
[`InterimAdvice()`](https://msetool.openmse.com/reference/InterimAdvice.md),
[`Interval()`](https://msetool.openmse.com/reference/Interval.md),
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
om <- OM(DataLag = 1)
DataLag(om)
#> [1] 1
DataLag(om) <- 2

# Preview which years are management years, and which data year each uses
om <- OM(CurrentYear = 2026, DataLag = 1, Interval = 1)
ManagementScheduleTable(om)
#> | Implementation Year | Calculation Year | Management Year? | TAC decision | DataYear used |
#> |---|---|---|---|---|
#> | 2027 | 2026 | Yes | Calculated in 2026, implemented 2027 | 2025 |
#> | 2028 | 2027 | Yes | Calculated in 2027, implemented 2028 | 2026 |
#> | 2029 | 2028 | Yes | Calculated in 2028, implemented 2029 | 2027 |
```
