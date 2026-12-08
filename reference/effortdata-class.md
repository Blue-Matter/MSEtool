# The `effortdata` S4 Class

Stores time series observations of fishing effort and associated
uncertainty. Used in the `Effort` slot of a
[data](https://msetool.openmse.com/reference/data-class.md) object.
Objects are typically created via
[`EffortData()`](https://msetool.openmse.com/reference/EffortData.md),
which documents all parameters in detail.

## Slots

- `Name`:

  `character` or `NULL`. Names of the fleets

- `Value`:

  `array` or `NULL`. Observed effort values with dimensions
  `[nYear x nFleet]`, or `[nYear x nFleet x nArea]` for effort by area
  (see the Data by area section of
  [data](https://msetool.openmse.com/reference/data-class.md)). See
  [`EffortData()`](https://msetool.openmse.com/reference/EffortData.md).

- `CV`:

  `array` or `NULL`. Coefficients of variation matching the dimensions
  of `Value`. See
  [`EffortData()`](https://msetool.openmse.com/reference/EffortData.md).

- `Units`:

  `character` or `NULL`. Units of effort measurement per fleet (e.g.,
  `"days"`, `"trips"`, `"unitless"`). See
  [`EffortData()`](https://msetool.openmse.com/reference/EffortData.md).

## See also

[`EffortData()`](https://msetool.openmse.com/reference/EffortData.md)
for the constructor and full parameter documentation.
[data](https://msetool.openmse.com/reference/data-class.md) for the
enclosing data object.

openMSE Technical Manual: [The Operating Model:
Data](https://docs.openmse.com/overview-objects.html#sec-primaryobjects-data)

Other data:
[`CatchData()`](https://msetool.openmse.com/reference/CatchData.md),
[`CompData()`](https://msetool.openmse.com/reference/CompData.md),
[`EffortData()`](https://msetool.openmse.com/reference/EffortData.md),
[`IndicesData()`](https://msetool.openmse.com/reference/IndicesData.md),
[`catchdata-class`](https://msetool.openmse.com/reference/catchdata-class.md),
[`compdata-class`](https://msetool.openmse.com/reference/compdata-class.md),
[`indicesdata-class`](https://msetool.openmse.com/reference/indicesdata-class.md)
