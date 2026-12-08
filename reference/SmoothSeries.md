# Smooth a Time Series with a Loess Polynomial Smoother

Fits a [`stats::loess()`](https://rdrr.io/r/stats/loess.html) smoother
to a numeric vector, for use inside a management procedure to reduce the
influence of observation noise in a data series (an index, effort,
catch, etc.) before it is used to set advice. `NA`s in `x` are dropped
before fitting and left as `NA` in the returned vector; all other
positions are replaced by their fitted value.

## Usage

``` r
SmoothSeries(x, Time = NULL, ENPMult = 0.3, Log = TRUE)
```

## Arguments

- x:

  Numeric vector to smooth. May contain `NA`s. When `Log = TRUE` (the
  default), every non-`NA` value must be strictly positive.

- Time:

  Numeric vector the same length as `x` giving the position of each
  observation (e.g. a vector of years). `NULL` (default) uses
  `seq_along(x)`, i.e. assumes `x` is regularly spaced.

- ENPMult:

  Fraction. Effective-number-of-parameters multiplier controlling the
  degree of smoothing; see Details. Default `0.3`.

- Log:

  Logical. If `TRUE` (default), the smoother is fit in log-space
  (`log(x)`) and back-transformed, appropriate for series that are
  strictly positive and multiplicative in their variability (most
  abundance indices, catch, and effort series). If `FALSE`, the smoother
  is fit to `x` directly.

## Value

A numeric vector the same length as `x`, with smoothed values in place
of every non-`NA` input and `NA` retained where `x` was `NA`.

## Details

The number of effective parameters used by the smoother is
`sum(!is.na(x)) * ENPMult`, so the degree of smoothing scales with the
length of the series: `ENPMult` close to `0` gives a very smooth fit
(few effective parameters), while `ENPMult` close to `1` tracks the
observations closely.

## See also

[`stats::loess()`](https://rdrr.io/r/stats/loess.html),
[`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md),
[`IndexTarget()`](https://msetool.openmse.com/reference/IndexMPs.md)

## Examples

``` r
set.seed(1)
index <- 1.5 * exp(-0.05 * (1:20)) * rlnorm(20, 0, 0.2)
index[15] <- NA # a missed survey year
SmoothSeries(index, ENPMult = 0.3)
#>  [1] 1.3050494 1.3106612 1.2983632 1.2714649 1.2338288 1.1745073 1.1129010
#>  [8] 1.0686882 1.0727315 1.0568926 0.9277167 0.8031790 0.7024042 0.6532587
#> [15]        NA 0.6115596 0.6154636 0.6325039 0.6587250 0.6974056

# An irregularly-spaced series (e.g. surveys in specific calendar years)
years <- c(2001, 2003, 2004, 2008, 2012, 2015, 2018, 2020)
SmoothSeries(index[1:8], Time = years, ENPMult = 0.5)
#> [1] 1.189269 1.321517 1.378897 1.509813 1.195752 1.057480 1.081455 1.194304

# A series that isn't strictly positive/multiplicative (e.g. an anomaly)
SmoothSeries(rnorm(20), Log = FALSE)
#>  [1]  0.91881112  0.41170595  0.02184971 -0.27564585 -0.47471741 -0.54966115
#>  [7] -0.51090553 -0.34379674 -0.11604975  0.10952021  0.33130257  0.45842668
#> [13]  0.13123001 -0.26313776 -0.60246417 -0.56164153 -0.36115717 -0.01690752
#> [19]  0.48717089  1.14885908
```
