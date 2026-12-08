# Calculate the Maximum Size Bin for a Length or Weight Distribution

Computes the upper bound of the size class range by finding the maximum
expected size across all simulations and ages, extended to `TruncSD`
standard deviations above the mean. Used by
[`.PopulateClasses()`](https://msetool.openmse.com/reference/dot-PopulateClasses.md)
to set default size class lower bounds.

## Usage

``` r
.CalcMaxBin(MeanAtAge, CVatAge, TruncSD = 2, dist = "normal")
```

## Arguments

- MeanAtAge:

  Numeric array of mean size-at-age (`Sim × Age × Year`).

- CVatAge:

  Numeric array of CV-at-age, matching the dimensions of `MeanAtAge`.

- TruncSD:

  Numeric. Number of standard deviations above the mean used to define
  the upper size bound. Default `2`.

- dist:

  Character. Distribution assumption. One of `"normal"` or
  `"lognormal"`.

## Value

A single integer: the ceiling of the maximum expected size across all
simulations, ages, and years.

## Details

For the normal distribution the upper bound is:
`max(mean + TruncSD * SD)`

For the log-normal distribution the upper bound is:
`max(exp(log_mean + TruncSD * CV))`

where `log_mean = log(MeanAtAge) - 0.5 * CV^2`.
