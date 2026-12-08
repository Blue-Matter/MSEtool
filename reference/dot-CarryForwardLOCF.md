# Last-Observation-Carried-Forward

Fills `NA` values in a numeric vector with the nearest preceding
non-`NA` value. Leading `NA`s (no preceding value) are left as `NA`.

## Usage

``` r
.CarryForwardLOCF(x)
```

## Arguments

- x:

  Numeric vector, possibly containing `NA`.

## Value

`x` with internal and trailing `NA` runs filled by carrying the last
valid value forward.
