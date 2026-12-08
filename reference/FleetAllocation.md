# Fleet Allocation of TAC for OM Objects

Access or replace the `CatchFrac` and `FleetAllocation` slots of an
[om](https://msetool.openmse.com/reference/om-class.md) object, which
together control how catch is split among fleets: `CatchFrac` as a
historical calibration target, `FleetAllocation` as the split applied to
a stock/complex-level TAC during projection. Also accepts
[hist](https://msetool.openmse.com/reference/hist-class.md) and
[mse](https://msetool.openmse.com/reference/mse-class.md) objects,
extracting the embedded `OM` slot transparently.

## Usage

``` r
CatchFrac(x)

CatchFrac(x) <- value

FleetAllocation(x)

FleetAllocation(x) <- value
```

## Arguments

- x:

  An [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- value:

  Replacement value; a named list of length 0 or `nStock(OM)`
  (`CatchFrac`) / the number of stock complexes (`FleetAllocation`),
  each element an `nSim` by `nFleet` matrix (or a single row recycled
  across sims) with rows summing to 1. `NULL` clears it.

## Value

- `CatchFrac()`/`FleetAllocation()` return the value of the
  corresponding slot.

- `CatchFrac<-()`/`FleetAllocation<-()` return `x` with the
  corresponding slot updated.

## Details

### `CatchFrac`

Only relevant when there is more than one fleet and a historical
`Depletion@Final` target is set for at least one stock. In that case,
catchability is calibrated during conditioning so that the modelled
catch split across fleets in the final historical year reproduces
`CatchFrac`. A `CatchFrac` of 0 for a fleet with effort means the fleet
does not catch that stock: its catchability for the stock is set to 0. A
fleet with no effort in the final historical year must have a
`CatchFrac` of 0. If left unspecified for a stock, `CatchFrac` is
instead derived from relative Effort times Catchability in the final
historical year, and used as-is (no calibration target).

### `FleetAllocation`

Controls how a stock/complex-level TAC is split among fleets during
projection - both TAC advice returned by an MP and `InterimAdvice`. For
each stock/complex, resolved in this order:

1.  Use `FleetAllocation` if specified.

2.  Fall back to the deprecated `Allocation` slot if specified (retained
    only so that objects saved before the `FleetAllocation` rename still
    carry their data; not user-facing, set `FleetAllocation` directly
    instead).

3.  Fall back to `CatchFrac` if specified.

4.  Derive from the mean relative removals (landings + discards) over
    the last five historical years.

## See also

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  constructor, [om](https://msetool.openmse.com/reference/om-class.md)
  for the class definition.

- [`HistoricalWeight()`](https://msetool.openmse.com/reference/SeasonalAllocation.md)/[`SeasonalAllocation()`](https://msetool.openmse.com/reference/SeasonalAllocation.md)
  for how a periodically-set TAC or Effort is further split across
  seasons.

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  accessors of the other `OM` slots.

openMSE Technical Manual: [TAC Allocation Across
Fleets](https://docs.openmse.com/tech-advice-multifleet.html#sec-tech-advice-multifleet-allocation)

Other om:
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
[`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md),
[`SeasonalSpatialOM`](https://msetool.openmse.com/reference/SeasonalSpatialOM.md),
[`SingleStockOM`](https://msetool.openmse.com/reference/SingleStockOM.md),
[`StockTargeting()`](https://msetool.openmse.com/reference/StockTargeting.md),
[`TwoFleetOM`](https://msetool.openmse.com/reference/TwoFleetOM.md),
[`om-class`](https://msetool.openmse.com/reference/om-class.md),
[`stocktransition-class`](https://msetool.openmse.com/reference/stocktransition-class.md)

## Examples

``` r
om <- OM(nSim = 10)
FleetAllocation(om) <- list(Stock1 = matrix(c(0.7, 0.3), 10, 2, byrow = TRUE))
FleetAllocation(om)
#> $Stock1
#>       [,1] [,2]
#>  [1,]  0.7  0.3
#>  [2,]  0.7  0.3
#>  [3,]  0.7  0.3
#>  [4,]  0.7  0.3
#>  [5,]  0.7  0.3
#>  [6,]  0.7  0.3
#>  [7,]  0.7  0.3
#>  [8,]  0.7  0.3
#>  [9,]  0.7  0.3
#> [10,]  0.7  0.3
#> 
```
