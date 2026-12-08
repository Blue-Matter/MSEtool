# Linearly Interpolate an Array Along the Age Dimension

Increases the resolution of the `Age` dimension of `array` by linearly
interpolating between existing age classes using
[`stats::approx()`](https://rdrr.io/r/stats/approxfun.html). All other
dimensions are preserved. The output is permuted back to match the
original dimension order.

## Usage

``` r
.LinearInterpolateAge(array, nSubAges = 12)
```

## Arguments

- array:

  A named-dimnames array with an `"Age"` dimension whose values are
  equally spaced numeric age classes.

- nSubAges:

  Integer. Number of sub-age intervals to insert between each pair of
  adjacent age classes. Default `12`.

## Value

An array with the same dimensions as `array` except that the `Age`
dimension is expanded from `n` classes to `(n - 1) * nSubAges + 1`
classes, with age labels rounded to 5 decimal places.
