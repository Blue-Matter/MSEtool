# Populate the Age-Size Key for a Length or Weight Object

Computes and stores the Age-Length Key (ALK) or Age-Weight Key (AWK) for
`object` by calling
[`CalcAgeSizeKey()`](https://msetool.openmse.com/reference/CalcAgeSizeKey.md)
with the object's `MeanAtAge`, `CVatAge`, `Classes`, `TruncSD`, and
`Dist` slots. If the object has a `Timing` slot, age class midpoints are
shifted by `object@Timing` before the key is computed. The result is
stored in `object@ALK` (if `type = "Length"`) or `object@AWK` (if
`type = "Weight"`).

## Usage

``` r
.PopulateASK(object, Ages = NULL, silent = FALSE, type = "Length")
```

## Arguments

- object:

  A [`Length()`](https://msetool.openmse.com/reference/Length.md) or
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md) object
  with slots `MeanAtAge`, `CVatAge`, `Classes` (lower bounds of size
  bins), `TruncSD`, and `Dist`.

- Ages:

  An [ages](https://msetool.openmse.com/reference/ages-class.md) object
  supplying age class values. Required.

- silent:

  Logical. If `TRUE`, suppresses messages from
  [`CalcAgeSizeKey()`](https://msetool.openmse.com/reference/CalcAgeSizeKey.md).
  Default `FALSE`.

- type:

  Character. One of `"Length"` (default) or `"Weight"`, controlling
  whether the result is stored in `object@ALK` or `object@AWK`.

## Value

`object` with `object@ALK` or `object@AWK` populated with a named array
of dimensions `Sim × Age × Class × Year`.
