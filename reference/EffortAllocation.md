# Fleet Allocation of Absolute Effort for OM Objects

Access or replace the `EffortAllocation` slot of an
[om](https://msetool.openmse.com/reference/om-class.md) object: the
fleet-level split applied when an MP returns a single, scalar, absolute
Effort recommendation (`EffType = "Abs"`) for a complex with more than
one fleet. Also accepts
[hist](https://msetool.openmse.com/reference/hist-class.md) and
[mse](https://msetool.openmse.com/reference/mse-class.md) objects,
extracting the embedded `OM` slot transparently.

## Usage

``` r
EffortAllocation(x)

EffortAllocation(x) <- value
```

## Arguments

- x:

  An [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- value:

  Replacement value; a named list of length 0 or the number of stock
  complexes, each element an `nSim` (or 1, recycled) by `nFleet` matrix
  with rows summing to 1. `NULL` clears it.

## Value

- `EffortAllocation()` returns the value of the `EffortAllocation` slot.

- `EffortAllocation<-()` returns `x` with the `EffortAllocation` slot
  updated.

## Details

A scalar `Advice@Effort` value is interpreted differently depending on
`EffType`:

- `EffType = "Rel"` (the default): the scalar is a fraction of the last
  historical year's effort, applied per fleet to that fleet's own
  historical level. Each fleet's share of total effort is preserved
  automatically, with no allocation step needed.

- `EffType = "Abs"`: the scalar is a single total effort value to be
  split across fleets. `EffortAllocation` supplies that split: for a
  complex with `nFleet > 1`, the total is multiplied by
  `EffortAllocation[[complex]][sim, ]` to get each fleet's absolute
  effort.

`EffortAllocation` is only consulted for this scalar-plus-`"Abs"` case.
It is ignored for scalar `"Rel"` effort, a length-`nFleet` effort vector
(already fleet-specific), a fleet x area effort matrix (already
fleet-specific), and any complex with only one fleet.

If unspecified for a complex, `EffortAllocation` falls back to the mean
relative effort by fleet over the last five historical years, i.e.
absolute effort is split in the same proportions the fleets have
historically fished in.

## See also

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  constructor, [om](https://msetool.openmse.com/reference/om-class.md)
  for the class definition.

- [`Advice()`](https://msetool.openmse.com/reference/Advice.md) for the
  interpretation of scalar Effort advice.

- [`FleetAllocation()`](https://msetool.openmse.com/reference/FleetAllocation.md)
  for the equivalent split applied to TAC.

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  accessors of the other `OM` slots.

Other om:
[`CatchFrac()`](https://msetool.openmse.com/reference/FleetAllocation.md),
[`ComplexOM`](https://msetool.openmse.com/reference/ComplexOM.md),
[`Complexes()`](https://msetool.openmse.com/reference/Complexes.md),
[`DataLag()`](https://msetool.openmse.com/reference/DataLag.md),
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
EffortAllocation(om) <- list(Stock1 = matrix(c(0.3, 0.7), 10, 2, byrow = TRUE))
EffortAllocation(om)
#> $Stock1
#>       [,1] [,2]
#>  [1,]  0.3  0.7
#>  [2,]  0.3  0.7
#>  [3,]  0.3  0.7
#>  [4,]  0.3  0.7
#>  [5,]  0.3  0.7
#>  [6,]  0.3  0.7
#>  [7,]  0.3  0.7
#>  [8,]  0.3  0.7
#>  [9,]  0.3  0.7
#> [10,]  0.3  0.7
#> 
```
