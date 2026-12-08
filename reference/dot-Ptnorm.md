# Distribution Function for a Symmetric Truncated Normal

Evaluates the cumulative distribution function of a normal distribution
truncated symmetrically around the mean at `± truncsd * sd`.

## Usage

``` r
.Ptnorm(q, mean, sd, truncsd)
```

## Arguments

- q:

  Quantile at which to evaluate the truncated CDF.

- mean:

  Mean of the normal distribution.

- sd:

  Standard deviation of the normal distribution.

- truncsd:

  Truncation distance in units of standard deviations.

## Value

A numeric vector of truncated cumulative probabilities, with length
equal to the recycled length of the input arguments.

## Details

For each element, probabilities are rescaled to the truncated support so
that the CDF is 0 below the lower bound and 1 above the upper bound.

The truncation interval is defined as `mean ± truncsd * sd`. Values of
`q` below this interval return 0, and values above return 1. Within the
interval, probabilities are computed by rescaling the normal CDF using
[`pnorm()`](https://rdrr.io/r/stats/Normal.html).

This is an internal helper used for likelihood and probability
calculations involving symmetrically truncated normal distributions.
