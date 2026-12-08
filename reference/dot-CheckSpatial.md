# Check and simplify spatial structure of a named array

If `array` lacks an `Area` dimension, has only one area, or is identical
across all areas, the `Area` dimension is dropped via
[`DropDimension()`](https://msetool.openmse.com/reference/dimension-utils.md).
Aborts if the array varies across areas, as spatial structure is not
currently supported.

## Usage

``` r
.CheckSpatial(array, name = NULL)
```

## Arguments

- array:

  A named array, optionally with an `Area` dimension.

- name:

  [`character()`](https://rdrr.io/r/base/character.html) or `NULL`. Name
  of the array used in the error message. Defaults to `NULL`.

## Value

`array` with the `Area` dimension dropped, or aborts if the array varies
across areas.
