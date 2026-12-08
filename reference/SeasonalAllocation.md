# Seasonal Allocation of TAC/Effort for OM Objects

Access or replace the `HistoricalWeight` and `SeasonalAllocation` slots
of an [om](https://msetool.openmse.com/reference/om-class.md) object.
Only relevant for seasonal OMs (`Seasons > 1`): together they control
how a periodically-set TAC (an MP is not necessarily called every
season - see
[`Interval()`](https://msetool.openmse.com/reference/Interval.md)) is
split across the seasons of the interval it covers. Also accepts
[hist](https://msetool.openmse.com/reference/hist-class.md) and
[mse](https://msetool.openmse.com/reference/mse-class.md) objects,
extracting the embedded `OM` slot transparently.

## Usage

``` r
HistoricalWeight(x)

HistoricalWeight(x) <- value

SeasonalAllocation(x)

SeasonalAllocation(x) <- value
```

## Arguments

- x:

  An [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- value:

  Replacement value; a named list of length 0 or the number of stock
  complexes. For `HistoricalWeight`, each element is a named numeric
  vector over fleet names with values in `[0,1]` (or a single unnamed
  value applied to every fleet). For `SeasonalAllocation`, each element
  is an `nSim` (or 1, recycled) by `Seasons` by `nFleet` array, each
  `[sim, , fleet]` slice summing to 1. `NULL` clears it.

## Value

- `HistoricalWeight()`/`SeasonalAllocation()` return the value of the
  corresponding slot.

- `HistoricalWeight<-()`/`SeasonalAllocation<-()` return `x` with the
  corresponding slot updated.

## Details

For each stock complex, `SeasonalAllocation` is resolved in this order:

1.  Use `SeasonalAllocation` if specified.

2.  Derive it from `HistoricalWeight`, blending, per fleet, the
    historical seasonal share of removals with the seasonal share of
    population biomass:
    `HistoricalWeight * historical_share + (1 - HistoricalWeight) * biomass_share`,
    pooled over the last `OM@Control$SeasonalAllocationYears` years
    (default `5`).

`HistoricalWeight = 1` (the default when unspecified) uses the
historical removals pattern only; `HistoricalWeight = 0` uses the
population biomass pattern only.

Effort advice from an MP that is not called every season is an annual
total effort for each fleet. `EffType = 'Rel'` is relative to the
fleet's total effort in the last historical year. Each year's effort is
split across seasons in proportion to the fleet's historical effort in
each season, pooled over the last `OM@Control$SeasonalAllocationYears`
years.

## See also

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  constructor, [om](https://msetool.openmse.com/reference/om-class.md)
  for the class definition.

- [`FleetAllocation()`](https://msetool.openmse.com/reference/FleetAllocation.md)
  for how a stock/complex TAC is split among fleets.

- [`Interval()`](https://msetool.openmse.com/reference/Interval.md) for
  the management update frequency that determines how many seasons a
  single TAC/Effort value covers.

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
om <- OM(Seasons = 4)
HistoricalWeight(om) <- list(Stock1 = c(F1 = 0.8, F2 = 1))
HistoricalWeight(om)
#> $Stock1
#>  F1  F2 
#> 0.8 1.0 
#> 
```
