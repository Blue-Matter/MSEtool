# Populate `MeanAtWeight` from `MeanAtAge`

Convenience wrapper around
[`.AtAge2AtSize()`](https://msetool.openmse.com/reference/dot-AtAge2AtSize.md)
for the weight case. Returns `object` unchanged if `MeanAtWeight` is
already populated and `replace = FALSE`.

## Usage

``` r
.MeanAtAge2MeanAtWeight(
  object,
  Weight,
  replace = FALSE,
  max1 = FALSE,
  Years = NULL,
  ASK = NULL
)
```

## Arguments

- object:

  An S4 object with slots `MeanAtAge` and `MeanAtWeight`.

- Weight:

  A [`Weight()`](https://msetool.openmse.com/reference/Weight.md)
  object.

- replace:

  Logical. If `TRUE`, recomputes `MeanAtWeight` even if already
  populated. Default `FALSE`.

- max1:

  Logical. Passed to
  [`.AtAge2AtSize()`](https://msetool.openmse.com/reference/dot-AtAge2AtSize.md).
  Default `FALSE`.

- Years:

  Numeric vector of years. Passed to
  [`.AtAge2AtSize()`](https://msetool.openmse.com/reference/dot-AtAge2AtSize.md).

- ASK:

  Optional pre-computed Age-Size Key. Passed to
  [`.AtAge2AtSize()`](https://msetool.openmse.com/reference/dot-AtAge2AtSize.md)
  as `ASKOverride`.

## Value

`object` with `object@MeanAtWeight` populated.
