# Extract and Validate the Age-Size Key from a Length or Weight Object

Retrieves the `ALK` slot from a
[`Length()`](https://msetool.openmse.com/reference/Length.md) object or
the `AWK` slot from a
[`Weight()`](https://msetool.openmse.com/reference/Weight.md) object and
aborts with an informative message if the slot is unpopulated.

## Usage

``` r
.GetASK(Length)
```

## Arguments

- Length:

  A [`Length()`](https://msetool.openmse.com/reference/Length.md) or
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md) object.

## Value

The Age-Size Key array.
