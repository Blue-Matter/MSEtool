# The `compdata` S4 Class

Stores age or size composition observations of catch samples. Used in
the `LandingsAtAge`, `DiscardsAtAge`, `LandingsAtSize`, and
`DiscardsAtSize` slots of a
[data](https://msetool.openmse.com/reference/data-class.md) object.
Objects are typically created via
[`CompData()`](https://msetool.openmse.com/reference/CompData.md), which
documents all parameters in detail.

## Slots

- `Name`:

  `character` or `NULL`. Fleet names, length `nFleet`.

- `Value`:

  `array` or `NULL`. Composition counts (not proportions) with
  dimensions `[nYear x nFleet x nClass]`. For age compositions the third
  dimension indexes a class grid shared by every fleet (see `Classes`).
  For size compositions the third dimension is a *fleet-relative
  position*, not a shared bin: fleets are not required to use the same
  size-class grid, so `nClass` is the largest class count among the
  object's fleets, and a fleet with fewer classes has unused (`NA`)
  cells at the end of its slice. Fleet compositions by area have a
  fourth dimension, `Area` (see the Data by area section of
  [data](https://msetool.openmse.com/reference/data-class.md)). See
  [`CompData()`](https://msetool.openmse.com/reference/CompData.md).

- `Classes`:

  `numeric`, `list`, or `NULL`. Lower bounds of the bins of the data,
  which need not match the classes of the operating model (see the Bins
  section of
  [`CompData()`](https://msetool.openmse.com/reference/CompData.md)).
  For age compositions, a numeric vector of class values (ages in years)
  shared by every fleet, length matching `dim(Value)[3]`. For size
  compositions, a `list` of numeric vectors, one per fleet (named to
  match `Name`), each giving that fleet's own lower bounds of size bins
  in the appropriate unit; bin `k` of fleet `fl` spans
  `[Classes[[fl]][k], Classes[[fl]][k+1])`, and `length(Classes[[fl]])`
  may be less than `dim(Value)[3]` (the unused tail of that fleet's
  slice in `Value`). See
  [`CompData()`](https://msetool.openmse.com/reference/CompData.md).

- `Units`:

  `character` or `NULL`. Units of the class variable (e.g., `"years"`,
  `"cm"`, `"mm"`), shared by every fleet. See
  [`CompData()`](https://msetool.openmse.com/reference/CompData.md).

- `Joint`:

  `logical`, named by fleet. `TRUE` for a fleet whose compositions in
  this object and in the other stock-specific objects of the same slot
  (see [data](https://msetool.openmse.com/reference/data-class.md)) are
  one sample per year: the counts of all those objects for that fleet
  and year share one sample size. Fleets not named are `FALSE`. See
  [`CompData()`](https://msetool.openmse.com/reference/CompData.md).

- `Log`:

  `list`. Internal named list storing diagnostics, warnings, and
  assumptions recorded during processing. See
  [`Log()`](https://msetool.openmse.com/reference/Log.md). Not intended
  for direct user access.

- `Misc`:

  `list`. Named list for additional composition-level metadata.

## See also

- [`CompData()`](https://msetool.openmse.com/reference/CompData.md) for
  the constructor and full parameter documentation.

- [data](https://msetool.openmse.com/reference/data-class.md) for the
  enclosing data object.

openMSE Technical Manual: [The Operating Model:
Data](https://docs.openmse.com/overview-objects.html#sec-primaryobjects-data)

Other data:
[`CatchData()`](https://msetool.openmse.com/reference/CatchData.md),
[`CompData()`](https://msetool.openmse.com/reference/CompData.md),
[`EffortData()`](https://msetool.openmse.com/reference/EffortData.md),
[`IndicesData()`](https://msetool.openmse.com/reference/IndicesData.md),
[`catchdata-class`](https://msetool.openmse.com/reference/catchdata-class.md),
[`effortdata-class`](https://msetool.openmse.com/reference/effortdata-class.md),
[`indicesdata-class`](https://msetool.openmse.com/reference/indicesdata-class.md)
