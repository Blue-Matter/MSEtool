# Linear interpolation of y at specified x values

Computes linear interpolation of `y` at levels `xlev` based on input
vectors `x` and `y`. Optionally prepends a zero-zero intercept and/or
restricts interpolation to ascending x values.

## Usage

``` r
.LinInterp(x, y, xlev, ascending = FALSE, zeroint = FALSE, Label = NULL)
```

## Arguments

- x:

  Numeric vector of x values.

- y:

  Numeric vector of y values, same length as `x`.

- xlev:

  Numeric value or vector at which to interpolate `y`.

- ascending:

  Logical; if `TRUE`, only considers x values up to the maximum in `x`
  for interpolation.

- zeroint:

  Logical; if `TRUE`, prepends a zero-zero intercept to `x` and `y`.

## Value

Numeric vector of interpolated y values corresponding to `xlev`.

## Details

Uses [`stats::approx()`](https://rdrr.io/r/stats/approxfun.html) with
`rule = 2` (constant extrapolation beyond range) and `ties = "ordered"`.
If `xlev` lies outside the interpolated range, a warning is issued.
