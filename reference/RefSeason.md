# Reference Point Season Handling for OM Objects

Access or replace the `RefSeason` and `RefEffortYears` slots of an
[om](https://msetool.openmse.com/reference/om-class.md) object. Only
relevant for seasonal OMs (`Seasons > 1`): both control how
equilibrium/MSY reference points (e.g. `BMSY`, `SBMSY`, `B0`, `SB0`,
`BLow`) are calculated from a seasonal per-recruit model. Also accepts
[hist](https://msetool.openmse.com/reference/hist-class.md) and
[mse](https://msetool.openmse.com/reference/mse-class.md) objects,
extracting the embedded `OM` slot transparently.

## Usage

``` r
RefSeason(x)

RefSeason(x) <- value

RefEffortYears(x)

RefEffortYears(x) <- value
```

## Arguments

- x:

  An [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- value:

  Replacement value; an integer vector of season indices (`RefSeason`,
  in `1..Seasons`) or a numeric vector of historical calendar years
  (`RefEffortYears`). `NULL` restores the default behaviour described in
  *Details*.

## Value

- `RefSeason()`/`RefEffortYears()` return the value of the corresponding
  slot.

- `RefSeason<-()`/`RefEffortYears<-()` return `x` with the corresponding
  slot updated.

## Details

### `RefSeason`

Reference point biomass quantities are a cross-sectional snapshot within
the annual cycle, so a season (or seasons) must be chosen at which to
take that snapshot. `NULL` (default) auto-detects, independently per
simulation, which season(s) have nonzero spawning contribution, and
averages the cross-sectional snapshot across them when more than one is
detected. Set `RefSeason` explicitly to override the auto-detection with
a fixed season index/indices.

### `RefEffortYears`

One or more historical calendar years whose relative seasonal
effort/catchability pattern fixes the seasonal *shape* of fishing
mortality used during per-recruit and MSY reference point optimization -
decoupled from the year used for the biological parameters themselves.
`NULL` (default) reuses the same year as the biological parameters. When
more than one year is given, the per-season effort is averaged across
those years before use.

## See also

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  constructor, [om](https://msetool.openmse.com/reference/om-class.md)
  for the class definition.

- [`CalcEquilibrium()`](https://msetool.openmse.com/reference/CalcEquilibrium.md),
  [`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md) for
  the reference point calculations that use these slots.

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  accessors of the other `OM` slots.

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
[`MPStartYear()`](https://msetool.openmse.com/reference/MPStartYear.md),
[`MultiStockOM`](https://msetool.openmse.com/reference/MultiStockOM.md),
[`OM()`](https://msetool.openmse.com/reference/OM.md),
[`OMControl`](https://msetool.openmse.com/reference/OMControl.md),
[`SeasonalSpatialOM`](https://msetool.openmse.com/reference/SeasonalSpatialOM.md),
[`SingleStockOM`](https://msetool.openmse.com/reference/SingleStockOM.md),
[`StockTargeting()`](https://msetool.openmse.com/reference/StockTargeting.md),
[`TwoFleetOM`](https://msetool.openmse.com/reference/TwoFleetOM.md),
[`om-class`](https://msetool.openmse.com/reference/om-class.md),
[`stocktransition-class`](https://msetool.openmse.com/reference/stocktransition-class.md)

## Examples

``` r
om <- OM(Seasons = 4)
RefSeason(om) <- 1L
RefSeason(om)
#> [1] 1
```
