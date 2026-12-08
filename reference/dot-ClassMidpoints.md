# Compute Bin Midpoints from Lower Bounds

Given a vector of bin lower bounds (as stored in `object@Classes`),
returns the midpoint of each bin. For bins 1 to n-1 the midpoint is the
average of consecutive lower bounds. For the final open-ended bin, the
midpoint is extrapolated using the same width as the preceding bin.

## Usage

``` r
.ClassMidpoints(Classes)
```

## Arguments

- Classes:

  Numeric vector of strictly increasing bin lower bounds.

## Value

Numeric vector of bin midpoints, same length as `Classes`.
