# Stock Targeting Constructor and Accessors

Construct a
[stocktargeting](https://msetool.openmse.com/reference/stocktargeting-class.md)
object, which describes how a fleet's fishing effort is distributed
among the stocks of a multi-stock operating model, or access the
`StockTargeting` slot of an operating model and the slots of a
[stocktargeting](https://msetool.openmse.com/reference/stocktargeting-class.md)
object.

## Usage

``` r
StockTargeting(
  Mean = NULL,
  Covariance = NULL,
  AC = NULL,
  Targeting = NULL,
  Misc = list()
)

StockTargeting(x) <- value

Covariance(x)

Covariance(x) <- value
```

## Arguments

- Mean:

  `array[sim, stock, fleet]` or `NULL`. Mean targeting weight for each
  simulation, stock, and fleet. When `Mean` is an
  [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object,
  `StockTargeting()` returns its `StockTargeting` slot (of the embedded
  `OM` for `hist` and `mse`).

- Covariance:

  `array[sim, stock_i, stock_j, fleet]` or `NULL`. Log-space residual
  covariance of the targeting weights.

- AC:

  `array[sim, stock, fleet]` or `NULL`. Lag-1 autocorrelation of the log
  targeting residuals.

- Targeting:

  `array[sim, stock, fleet, year]` or `NULL`. Realised targeting
  deviations.

- Misc:

  `list`. Used internally. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- x:

  An [om](https://msetool.openmse.com/reference/om-class.md) object, for
  `StockTargeting<-`; a
  [stocktargeting](https://msetool.openmse.com/reference/stocktargeting-class.md)
  object, for `Covariance()` and `Covariance<-`.

- value:

  A
  [stocktargeting](https://msetool.openmse.com/reference/stocktargeting-class.md)
  object, for `StockTargeting<-`; an array, for `Covariance<-`.

## Value

- `StockTargeting()` returns a
  [stocktargeting](https://msetool.openmse.com/reference/stocktargeting-class.md)
  object.

- `StockTargeting<-` returns the
  [om](https://msetool.openmse.com/reference/om-class.md) object `x`
  with the `StockTargeting` slot replaced; it can only be replaced in
  [om](https://msetool.openmse.com/reference/om-class.md) objects.

- `Covariance()` returns the `Covariance` slot, and `Covariance<-`
  returns `x` with the slot replaced.

## Details

The slots are populated by
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) (see
[`FitStockTargeting()`](https://msetool.openmse.com/reference/FitStockTargeting.md)
and
[`GenerateStockTargeting()`](https://msetool.openmse.com/reference/GenerateStockTargeting.md)),
so they rarely need to be set manually.

[`Mean()`](https://msetool.openmse.com/reference/PM-accessors.md),
[`AC()`](https://msetool.openmse.com/reference/Obs-accessors.md), and
[`Targeting()`](https://msetool.openmse.com/reference/Effort.md) also
access the corresponding slots of a
[stocktargeting](https://msetool.openmse.com/reference/stocktargeting-class.md)
object.

## See also

[stocktargeting](https://msetool.openmse.com/reference/stocktargeting-class.md),
[`GenerateStockTargeting()`](https://msetool.openmse.com/reference/GenerateStockTargeting.md),
[`FitStockTargeting()`](https://msetool.openmse.com/reference/FitStockTargeting.md),
[`StockTargetingLambda()`](https://msetool.openmse.com/reference/Effort.md)

openMSE Technical Manual: [Stock
Targeting](https://docs.openmse.com/tech-stock-targeting.html)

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
[`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md),
[`SeasonalSpatialOM`](https://msetool.openmse.com/reference/SeasonalSpatialOM.md),
[`SingleStockOM`](https://msetool.openmse.com/reference/SingleStockOM.md),
[`TwoFleetOM`](https://msetool.openmse.com/reference/TwoFleetOM.md),
[`om-class`](https://msetool.openmse.com/reference/om-class.md),
[`stocktransition-class`](https://msetool.openmse.com/reference/stocktransition-class.md)

## Examples

``` r
st <- StockTargeting(MultiStockOM)
```
