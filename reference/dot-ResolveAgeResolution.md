# Interpolate MeanAtAge and Recalculate Age-Size Key at Higher Age Resolution

When the number of age classes is below `minAgeRes`, linearly
interpolates `ObjectMeanAtAge` to a finer age resolution via
[`.LinearInterpolateAge()`](https://msetool.openmse.com/reference/dot-LinearInterpolateAge.md)
and recomputes the Age-Size Key at the same resolution via
[`CalcAgeSizeKey()`](https://msetool.openmse.com/reference/CalcAgeSizeKey.md).
Returns both arrays unchanged if resolution is already sufficient or
`nAge >= minAgeRes`.

## Usage

``` r
.ResolveAgeResolution(
  ObjectMeanAtAge,
  LengthMeanAtAge,
  LengthCVatAge,
  ASK,
  Length,
  nAge,
  minAgeRes,
  ASKOverride
)
```

## Arguments

- ObjectMeanAtAge:

  Numeric array of mean-at-age values (`Sim × Age × Year` or
  `Sim × Age × Year × Area`).

- LengthMeanAtAge:

  Numeric array of length mean-at-age from the
  [`Length()`](https://msetool.openmse.com/reference/Length.md) or
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md) object.

- LengthCVatAge:

  Numeric array of CV-at-age from the
  [`Length()`](https://msetool.openmse.com/reference/Length.md) or
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md) object,
  already extended to match `AgeClasses`.

- ASK:

  Age-Size Key array (`Sim × Age × Class × Year`). Returned unchanged if
  `nAge >= minAgeRes` or `ASKOverride` is supplied.

- Length:

  A [`Length()`](https://msetool.openmse.com/reference/Length.md) or
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md) object
  supplying `Classes`, `TruncSD`, and `Dist` for
  [`CalcAgeSizeKey()`](https://msetool.openmse.com/reference/CalcAgeSizeKey.md).

- nAge:

  Integer. Current number of age classes.

- minAgeRes:

  Integer. Minimum age classes required before interpolation is
  triggered.

- ASKOverride:

  Optional pre-computed Age-Size Key. If non-`NULL` and interpolation is
  triggered, this is used instead of calling
  [`CalcAgeSizeKey()`](https://msetool.openmse.com/reference/CalcAgeSizeKey.md).

## Value

A named list with elements `ObjectMeanAtAge` and `ASK`, both at the
resolved age resolution.
