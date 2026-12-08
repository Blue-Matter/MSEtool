# Multinomial inverse logit (softmax)

Maps a vector of real values, or each row of a matrix, to proportions
that sum to 1.

## Usage

``` r
ilogitm(x)
```

## Arguments

- x:

  A numeric vector, or a matrix whose rows are transformed
  independently.

## Value

An object of the same shape as `x`, summing to 1 overall (vector) or by
row (matrix).
