# Convert Mean-at-Age to Mean-at-Size

Populates `object@MeanAtLength` (or `object@MeanAtWeight`) by projecting
`object@MeanAtAge` through a column-standardised Age-Size Key (ALK or
AWK) from a
[`Length()`](https://msetool.openmse.com/reference/Length.md) or
[`Weight()`](https://msetool.openmse.com/reference/Weight.md) object. If
the number of age classes is below `minAgeRes`, both `MeanAtAge` and the
Age-Size Key are linearly interpolated to a finer age resolution before
conversion, ensuring the at-age schedule has sufficient resolution to
fill all size classes. Returns `object` unchanged if
`MeanAtLength`/`MeanAtWeight` is already populated.

## Usage

``` r
.AtAge2AtSize(
  object,
  Length,
  max1 = TRUE,
  Years = NULL,
  ASKOverride = NULL,
  minAgeRes = 50
)
```

## Arguments

- object:

  An S4 object with slots `MeanAtAge` (array: `Sim × Age × Year` or
  `Sim × Age × Year × Area`) and `MeanAtLength`/ `MeanAtWeight` (`NULL`
  if not yet populated, or a plain numeric vector of length `nClass`).

- Length:

  A [`Length()`](https://msetool.openmse.com/reference/Length.md) or
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md) object
  supplying `MeanAtAge`, `CVatAge`, `Classes`, `TruncSD`, `Dist`, and
  either an `ALK` or `AWK` slot (array: `Sim × Age × Class × Year`).

- max1:

  Logical. If `TRUE`, standardises output so the maximum value across
  size classes is 1. Default `TRUE`.

- Years:

  Numeric vector of years. If `NULL` (default), the union of years in
  `object@MeanAtAge` and the Age-Size Key is used.

- ASKOverride:

  Optional pre-computed Age-Size Key array, used in place of calling
  [`CalcAgeSizeKey()`](https://msetool.openmse.com/reference/CalcAgeSizeKey.md)
  when interpolation is triggered. Avoids redundant computation in
  repeated calls.

- minAgeRes:

  Integer. Minimum number of age classes required before linear
  interpolation to a finer age resolution is triggered. Default `50`.

## Value

`object` with `object@MeanAtLength` and `object@Classes` populated.
