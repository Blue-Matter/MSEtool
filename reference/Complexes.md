# Stock Complexes and Relations

Access and replace the `Complexes` and `Relations` slots of an
[om](https://msetool.openmse.com/reference/om-class.md) object. Also
accepts [hist](https://msetool.openmse.com/reference/hist-class.md) and
[mse](https://msetool.openmse.com/reference/mse-class.md) objects,
extracting the embedded `OM` slot.

## Usage

``` r
Complexes(x)

Complexes(x) <- value

Relations(x)

Relations(x) <- value
```

## Arguments

- x:

  An [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- value:

  The value to assign to the slot.

## Value

- `Complexes()` and `Relations()` return the value of the slot.

- Replacement functions return `x` with the slot updated to `value`.

## Details

- `Complexes`: a named list defining the stock complexes used for data
  aggregation and management. Each element is a vector of the stocks in
  the complex. When `Complexes` is empty,
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)
  creates the complexes, linking stocks that share fleets.

- `Relations`: a list of biological or ecological relationships among
  stocks (e.g. predator-prey). Relationships among stocks are not
  modelled, and
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)
  records a warning in the log (see
  [`Log()`](https://msetool.openmse.com/reference/Log.md)) when
  `Relations` is not empty.

Both slots are used to simulate the historical dynamics and can only be
replaced in [om](https://msetool.openmse.com/reference/om-class.md)
objects.

## See also

[`ComplexNames()`](https://msetool.openmse.com/reference/Names.md),
[`nComplex()`](https://msetool.openmse.com/reference/Dimensions.md),
[`Herm()`](https://msetool.openmse.com/reference/Herm.md),
[`StockTargeting()`](https://msetool.openmse.com/reference/StockTargeting.md)

openMSE Technical Manual: [Stock
Complexes](https://docs.openmse.com/concept-complexes.html)

Other om:
[`CatchFrac()`](https://msetool.openmse.com/reference/FleetAllocation.md),
[`ComplexOM`](https://msetool.openmse.com/reference/ComplexOM.md),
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
