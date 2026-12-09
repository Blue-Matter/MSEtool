# The `catchdata` S4 Class

Stores time series observations of landed catch or dead discards and
associated uncertainty. Used in the `Landings` and `Discards` slots of a
[data](https://msetool.openmse.com/reference/data-class.md) object.
`Discards` always means dead discards: fish released alive are not
included. Objects are typically created via
[`CatchData()`](https://msetool.openmse.com/reference/CatchData.md),
which documents all parameters in detail.

## Slots

- `Name`:

  `character` or `NULL`. Fleet names, length `nFleet`.

- `Value`:

  `array` or `NULL`. Observed catch values with dimensions
  `[nYear x nFleet]`, or `[nYear x nFleet x nArea]` for catch by area
  (see the Data by area section of
  [data](https://msetool.openmse.com/reference/data-class.md)). See
  [`CatchData()`](https://msetool.openmse.com/reference/CatchData.md).

- `CV`:

  `array` or `NULL`. Coefficients of variation matching the dimensions
  of `Value`. See
  [`CatchData()`](https://msetool.openmse.com/reference/CatchData.md).

- `Units`:

  `character` or `NULL`. Units of catch measurement per fleet:
  `"Biomass"`, `"Number"`, or a mass or count unit (e.g. `"t"`, `"kg"`,
  `"n"`). See
  [`CatchData()`](https://msetool.openmse.com/reference/CatchData.md)
  and
  [`CheckCatch()`](https://msetool.openmse.com/reference/CheckCatch.md)
  for the consequences of `Landings` and `Discards` having mismatched
  units.

- `Ref`:

  `array` or `NULL`. Reference catch values (e.g., a historical
  baseline), matching the dimensions of `Value`. See
  [`CatchData()`](https://msetool.openmse.com/reference/CatchData.md).

- `RefCV`:

  `array` or `NULL`. Coefficients of variation for the reference values,
  matching the dimensions of `Ref`. See
  [`CatchData()`](https://msetool.openmse.com/reference/CatchData.md).

## See also

[`CatchData()`](https://msetool.openmse.com/reference/CatchData.md) for
the constructor and full parameter documentation.
[data](https://msetool.openmse.com/reference/data-class.md) for the
enclosing data object.

openMSE Technical Manual: [The Operating Model:
Data](https://docs.openmse.com/start-objects.html#sec-primaryobjects-data)

Other data:
[`CatchData()`](https://msetool.openmse.com/reference/CatchData.md),
[`CompData()`](https://msetool.openmse.com/reference/CompData.md),
[`EffortData()`](https://msetool.openmse.com/reference/EffortData.md),
[`IndicesData()`](https://msetool.openmse.com/reference/IndicesData.md),
[`compdata-class`](https://msetool.openmse.com/reference/compdata-class.md),
[`effortdata-class`](https://msetool.openmse.com/reference/effortdata-class.md),
[`indicesdata-class`](https://msetool.openmse.com/reference/indicesdata-class.md)
