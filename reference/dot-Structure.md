# Reshape a Value into a Standard Simulation Array

Coerces `value` into an array with dimensions specified by `out`,
setting the size of the `req` dimension to `length(value)` and all
others to 1. If `value` is already an array of the correct rank it is
returned unchanged. Aborts if `value` has more dimensions than `out`.

## Usage

``` r
.Structure(value, out = c("nSim", "nage", "nTS"), req = "nage")
```

## Arguments

- value:

  A scalar, vector, or array.

- out:

  Character vector of dimension names in order. Default
  `c('nSim', 'nage', 'nTS')`.

- req:

  Character scalar. The dimension name whose size should equal
  `length(value)` when `value` is not already an array. Default
  `'nage'`.

## Value

An array with `length(out)` dimensions.
