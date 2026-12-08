# Convert Mean-at-Size to Mean-at-Age

Populates `object@MeanAtAge` by passing `object@MeanAtLength` (or
`object@MeanAtWeight`) through the Age-Size Key stored in `Length`.
Handles optional simulation and area dimensions. Early-exits when all
values are effectively 1 or 0. Returns `object` unchanged if `MeanAtAge`
is already populated.

## Usage

``` r
.AtSize2AtAge(object, Length, max1 = FALSE, allow_shortcut = TRUE)
```

## Arguments

- object:

  An S4 object with slots `MeanAtLength` or `MeanAtWeight` (array:
  `Sim × Class × Year` or `Sim × Class × Year × Area`, or a plain
  numeric vector of length `nClass`) and `MeanAtAge` (`NULL` if not yet
  populated).

- Length:

  A [`Length()`](https://msetool.openmse.com/reference/Length.md) or
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md) object
  supplying an `ALK` or `AWK` slot (array: `Sim × Age × Class × Year`).

- max1:

  Logical. If `TRUE`, forces `max(MeanAtAge) == 1` via
  `.CheckSelectivityMaximum`, correcting cases where
  selectivity-at-length produces an apical selectivity-at-age below 1.
  Default `FALSE`.

- allow_shortcut:

  Logical. If `TRUE` (default), skips the age-length-key math and fills
  `MeanAtAge` with a constant `1` (or `tiny`) when `MeanAtSize` is
  uniformly ~1 (or ~0). Valid only for proportion values like
  selectivity/retention.

## Value

`object` with `object@MeanAtAge` populated.

## Details

When `max1 = TRUE`, selectivity-at-age values are rescaled so the
maximum across age classes equals 1. This is sometimes necessary because
a selectivity-at-length schedule can produce a maximum
selectivity-at-age below 1, which is technically correct but can cause
unexpected behaviour in downstream calculations.
