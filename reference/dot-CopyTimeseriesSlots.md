# Copy and Subset Historical Time-Series Slots into an `mse` Object

Copies each slot other than `Misc` from the
[timeseries](https://msetool.openmse.com/reference/timeseries-class.md)
inherited by `Hist` into the corresponding slot of `MSE@Hist`,
subsetting each array to the historical years only via `.SubsetYear`.

## Usage

``` r
.CopyTimeseriesSlots(MSE, Hist)
```

## Arguments

- MSE:

  An [mse](https://msetool.openmse.com/reference/mse-class.md) object
  whose `Hist` slot will be populated.

- Hist:

  A populated
  [hist](https://msetool.openmse.com/reference/hist-class.md) object.

## Value

`MSE` with `MSE@Hist` slots populated and subsetted to the historical
period.
