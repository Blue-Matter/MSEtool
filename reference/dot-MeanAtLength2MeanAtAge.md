# Populate `MeanAtAge` from `MeanAtLength`

Convenience wrapper around
[`.AtSize2AtAge()`](https://msetool.openmse.com/reference/dot-AtSize2AtAge.md)
for the length case. Returns `object` unchanged if `MeanAtLength` is
`NULL` or `MeanAtAge` is already populated.

## Usage

``` r
.MeanAtLength2MeanAtAge(object, Length, max1 = FALSE)
```

## Arguments

- object:

  An S4 object with slots `MeanAtLength` and `MeanAtAge`.

- Length:

  A [`Length()`](https://msetool.openmse.com/reference/Length.md)
  object.

- max1:

  Logical. Passed to
  [`.AtSize2AtAge()`](https://msetool.openmse.com/reference/dot-AtSize2AtAge.md).
  Default `FALSE`.

## Value

`object` with `object@MeanAtAge` populated.
