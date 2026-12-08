# Test Whether an Object is Empty

Returns `TRUE` if an object contains no user-supplied information — i.e.
it is either a freshly constructed default object or all of its slots
are `NULL`, zero-length, or entirely `NA`.

## Usage

``` r
EmptyObject(object)
```

## Arguments

- object:

  An S4 object, or any R object.

  For S4 objects, `EmptyObject()` first checks whether the object is
  identical to a freshly constructed default of the same class via
  [`isNewObject()`](https://msetool.openmse.com/reference/isNewObject.md).
  If so, it returns `TRUE` immediately.

  Otherwise it inspects every slot recursively:

  - Slots containing functions are skipped.

  - Slots containing nested S4 objects are tested recursively via
    `EmptyObject()`.

  - All other slots are considered empty if they are `NULL`,
    zero-length, or entirely `NA`.

  `EmptyObject()` returns `TRUE` only when every slot passes the
  emptiness check. A single non-empty slot causes the object to be
  considered non-empty.

  For non-S4 objects, `EmptyObject()` returns `TRUE` if the object has
  length zero or consists entirely of `NA` values.

  `EmptyObject()` is used throughout the `Populate*()` functions as an
  early exit guard: if an object is empty, population is skipped and the
  object is returned unchanged.

## Value

A length-1 logical.

## See also

[`isNewObject()`](https://msetool.openmse.com/reference/isNewObject.md)

## Examples

``` r
# A freshly constructed object is empty
EmptyObject(CompObs())
#> [1] TRUE

# An object with any slot filled is not empty
EmptyObject(CompObs(SampleSize = 200))
#> [1] FALSE

# Non-S4 objects
EmptyObject(NULL)
#> [1] TRUE
EmptyObject(numeric(0))
#> [1] TRUE
EmptyObject(c(NA, NA))
#> [1] TRUE
```
