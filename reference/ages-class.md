# The `ages` S4 Class

Defines the discrete age structure of a
[stock](https://msetool.openmse.com/reference/stock-class.md) object.
Objects are typically created via
[`Ages()`](https://msetool.openmse.com/reference/Ages.md), which
documents all parameters and validates inputs.

## Details

An object is considered uninitialised when `MaxAge` or `MinAge` is
`numeric(0)`.

Validity is enforced on non-empty objects: `MaxAge` and `MinAge` must be
finite scalars, `MinAge` must be non-negative, `MaxAge >= MinAge`, and
`Units` must be a scalar string accepted by
[`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md).

Direct construction via
[`methods::new()`](https://rdrr.io/r/methods/new.html) is not
recommended; use
[`Ages()`](https://msetool.openmse.com/reference/Ages.md) instead, which
populates `Classes` automatically.

## Slots

- `MaxAge`:

  `numeric(1)`. Maximum age in units of `Units`. When
  `PlusGroup = TRUE`, fish older than this age are pooled into the plus
  group.

- `MinAge`:

  `numeric(1)`. Minimum (youngest) age class in units of `Units`. Must
  be non-negative and less than or equal to `MaxAge`.

- `Units`:

  `character(1)`. Time unit for `MinAge` and `MaxAge`. Must be one of
  the values returned by
  [`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md)
  (e.g., `"year"`).

- `PlusGroup`:

  `logical(1)`. If `TRUE`, `MaxAge` is treated as an open-ended plus
  group that accumulates all fish at or beyond that age.

- `Classes`:

  `numeric`. Vector of age classes in years, derived automatically from
  `MinAge`, `MaxAge`, and `Units` by
  [`CalcAgeClasses()`](https://msetool.openmse.com/reference/CalcAgeClasses.md).
  Not intended to be set directly; use
  [`Ages()`](https://msetool.openmse.com/reference/Ages.md) to trigger
  recalculation.

## See also

- [`Ages()`](https://msetool.openmse.com/reference/Ages.md) for the
  constructor and slot-accessor functions.

- [stock](https://msetool.openmse.com/reference/stock-class.md) for the
  enclosing object.

- [`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md)
  for accepted unit strings.

- [`Classes()`](https://msetool.openmse.com/reference/Model-accessors.md)
  to retrieve the computed age-class vector.

Other ages: [`Ages()`](https://msetool.openmse.com/reference/Ages.md)
