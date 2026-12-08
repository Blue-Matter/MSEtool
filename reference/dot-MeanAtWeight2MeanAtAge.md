# Populate `MeanAtAge` from `MeanAtWeight`

Convenience wrapper around
[`.AtSize2AtAge()`](https://msetool.openmse.com/reference/dot-AtSize2AtAge.md)
for the weight case. Returns `object` unchanged if `MeanAtWeight` is
`NULL` or `MeanAtAge` is already populated.

## Usage

``` r
.MeanAtWeight2MeanAtAge(object, Weight, max1 = FALSE)
```

## Arguments

- object:

  An S4 object with slots `MeanAtWeight` and `MeanAtAge`.

- Weight:

  A [`Weight()`](https://msetool.openmse.com/reference/Weight.md)
  object.

- max1:

  Logical. Passed to
  [`.AtSize2AtAge()`](https://msetool.openmse.com/reference/dot-AtSize2AtAge.md).
  Default `FALSE`.

## Value

`object` with `object@MeanAtAge` populated.
