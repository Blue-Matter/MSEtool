# Calculate the Asymptotic Spatial Distribution of a Movement Matrix

Computes the stationary (asymptotic) distribution of a Markov chain
movement matrix — the long-run proportion of the population expected to
occupy each area. For a 2-area matrix a closed-form solution is used.
For larger matrices, either a linear-algebra or iterative Markov chain
approach is available.

## Usage

``` r
CalcAsymDist(Movement, method = c("la", "mc"), tol = 1e-10, maxiter = 10000)
```

## Arguments

- Movement:

  A square row-stochastic matrix of dimensions `nArea × nArea`, where
  `Movement[i, j]` is the probability of moving from area `i` to area
  `j`. All rows must sum to 1.

- method:

  Character. Solution method for matrices larger than 2 × 2. One of
  `"la"` (linear algebra; default) or `"mc"` (Markov chain iteration).
  Partially matched.

- tol:

  Numeric. Convergence tolerance. Used to check row sums, detect
  reducible 2-area chains, clamp near-zero negative probabilities, and
  assess convergence of the `"mc"` method. Default `1e-10`.

- maxiter:

  Integer. Maximum number of iterations for the `"mc"` method. A warning
  is emitted if convergence is not reached. Default `1e4`.

## Value

A numeric vector of length `nArea` giving the stationary probability of
occupying each area. Values sum to 1.

## Details

The movement matrix is treated as a row-stochastic transition matrix,
where `Movement[i, j]` is the probability of moving from area `i` to
area `j`. Diagonal entries represent the probability of remaining in an
area. All rows must sum to 1.

Two solution methods are available for matrices larger than 2 × 2 via
the `method` argument:

- `"la"` (default): solves the system `pi * P = pi` subject to
  `sum(pi) = 1` using least-squares linear algebra
  (`solve(t(A) %*% A, t(A) %*% B)`). Exact and fast for well-conditioned
  matrices.

- `"mc"`: iteratively multiplies the current distribution by `Movement`
  until convergence. More robust for nearly-reducible chains but slower.

For 2-area matrices the stationary distribution is computed analytically
regardless of `method`:

`pi[1] = P[2,1] / (P[1,2] + P[2,1])`

`pi[2] = P[1,2] / (P[1,2] + P[2,1])`

## See also

[`Spatial()`](https://msetool.openmse.com/reference/Spatial.md),
[`CalcUnfishedDist()`](https://msetool.openmse.com/reference/CalcUnfishedDist.md)

openMSE Technical Manual: [Unfished Spatial
Distribution](https://docs.openmse.com/tech-unfished.html#sec-tech-unfished-spatial)

## Examples

``` r
# 2-area movement matrix
M <- matrix(c(0.8, 0.2,
              0.3, 0.7), nrow=2, byrow=TRUE)
CalcAsymDist(M)
#> [1] 0.6 0.4

# 3-area movement matrix using linear algebra (default)
M3 <- matrix(c(0.7, 0.2, 0.1,
               0.1, 0.8, 0.1,
               0.2, 0.2, 0.6), nrow=3, byrow=TRUE)
CalcAsymDist(M3)
#> [1] 0.3 0.5 0.2

# Using Markov chain iteration
CalcAsymDist(M3, method="mc")
#> [1] 0.3 0.5 0.2
```
