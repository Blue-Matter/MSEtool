# Closed-Form Asymptotic Distribution for a 2-Area Movement Matrix

Computes the stationary distribution analytically for a 2 × 2
row-stochastic movement matrix. Called by
[`CalcAsymDist()`](https://msetool.openmse.com/reference/CalcAsymDist.md)
when `nrow(Movement) == 2`.

## Usage

``` r
.CalcAsymDist2Area(Movement, tol = 1e-10)
```

## Arguments

- Movement:

  A 2 × 2 row-stochastic matrix.

- tol:

  Numeric. Tolerance for detecting a reducible chain (both off-diagonal
  entries near zero). Default `1e-10`.

## Value

A numeric vector of length 2.
