# Check Whether an Array is Constant Across Years

A convenience wrapper around
[`.UniqueYears()`](https://msetool.openmse.com/reference/dot-UniqueYears.md)
that returns a logical indicating whether all year slices in `array` are
identical, or optionally returns the unique year indices directly.
Non-array inputs are treated as constant (returns `TRUE`).

## Usage

``` r
.IdenticalYears(array, logical = TRUE)
```

## Arguments

- array:

  A named-dimnames array, or any non-array object.

- logical:

  Logical. If `TRUE` (default), returns a single `TRUE`/`FALSE`
  indicating whether the array is constant across years. If `FALSE`,
  returns the integer vector of unique year indices from
  [`.UniqueYears()`](https://msetool.openmse.com/reference/dot-UniqueYears.md).

## Value

If `logical = TRUE`, a single logical: `TRUE` if all year slices are
identical (or if `array` is not an array), `FALSE` otherwise. If
`logical = FALSE`, the integer vector returned by
[`.UniqueYears()`](https://msetool.openmse.com/reference/dot-UniqueYears.md).
