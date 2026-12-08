# Draw from a Truncated Normal Distribution

Generates random deviates from a normal distribution with mean `mu` and
standard deviation `sigma`, truncated to the interval `lower`, `upper`.

## Usage

``` r
.Rtnorm(n, mu, sigma, lower, upper)
```

## Arguments

- n:

  Number of random values to generate. Must be a non-negative scalar.

- mu:

  Mean of the normal distribution.

- sigma:

  Standard deviation of the normal distribution. Must be strictly
  positive.

- lower:

  Lower truncation bound.

- upper:

  Upper truncation bound.

## Value

A numeric vector of length `n` containing truncated normal draws

## Details

Arguments `mu`, `sigma`, `lower`, and `upper` follow standard R
recycling rules. An error is raised if the truncation interval has zero
probability mass or if invalid parameter values are supplied.
