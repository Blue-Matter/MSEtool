# The `indicesdata` S4 Class

Stores abundance or biomass index observations from fishery-dependent
(CPUE) or fishery-independent (Survey) sources, including observation
uncertainty, reference values, and timing. Used in the `CPUE` and
`Survey` slots of a
[data](https://msetool.openmse.com/reference/data-class.md) object.
Objects are typically created via
[`IndicesData()`](https://msetool.openmse.com/reference/IndicesData.md),
which documents all parameters in detail.

## Slots

- `Name`:

  `character` or `NULL`. Name of the index. See
  [`IndicesData()`](https://msetool.openmse.com/reference/IndicesData.md).

- `Value`:

  `array` or `NULL`. Observed index values with dimensions
  `[nYear x nIndex]`. See
  [`IndicesData()`](https://msetool.openmse.com/reference/IndicesData.md).

- `CV`:

  `array` or `NULL`. Coefficients of variation for the index
  observations, matching the dimensions of `Value`. See
  [`IndicesData()`](https://msetool.openmse.com/reference/IndicesData.md).

- `Units`:

  `character` or `NULL`. Units of the index (e.g., `"kg/trip"`,
  `"numbers/tow"`). See
  [`IndicesData()`](https://msetool.openmse.com/reference/IndicesData.md).

- `Ref`:

  `numeric` or `NULL`. Reference value for each index (e.g., a
  historical mean or target level). See
  [`IndicesData()`](https://msetool.openmse.com/reference/IndicesData.md).

- `RefCV`:

  `array` or `NULL`. Coefficients of variation for the reference values,
  matching the dimensions of `Ref`. See
  [`IndicesData()`](https://msetool.openmse.com/reference/IndicesData.md).

- `Timing`:

  `numeric`. Timing of each observation as a fraction of the time step
  (0-1). Simulated indices are decayed by the mortality accrued up to
  that point; `0` (default) observes the population at the start of the
  time step. See
  [`IndicesData()`](https://msetool.openmse.com/reference/IndicesData.md).

- `Misc`:

  A named list for any additional index-level metadata.

## See also

[`IndicesData()`](https://msetool.openmse.com/reference/IndicesData.md)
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
[`effortdata-class`](https://msetool.openmse.com/reference/effortdata-class.md)
