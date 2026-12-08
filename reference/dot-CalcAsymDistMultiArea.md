# Asymptotic Distribution for a Multi-Area Movement Matrix

Computes the stationary distribution of a row-stochastic movement matrix
with 3 or more areas using either a linear-algebra or iterative Markov
chain approach. Called by
[`CalcAsymDist()`](https://msetool.openmse.com/reference/CalcAsymDist.md)
when `nrow(Movement) > 2`.

## Usage

``` r
.CalcAsymDistMultiArea(
  Movement,
  method = c("la", "mc"),
  tol = 1e-10,
  maxiter = 10000
)
```

## Arguments

- Movement:

  A square row-stochastic matrix with `nArea >= 3` rows.

- method:

  Character. One of `"la"` (linear algebra; default) or `"mc"` (Markov
  chain iteration). Partially matched.

- tol:

  Numeric. Convergence tolerance and threshold for clamping near-zero
  negative values. Default `1e-10`.

- maxiter:

  Integer. Maximum iterations for `method = "mc"`. Default `1e4`.

## Value

A numeric vector of length `nArea` summing to 1. Emits a warning if
`method = "mc"` does not converge within `maxiter`.
