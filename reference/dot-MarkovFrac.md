# Construct a Row-Stochastic Movement Matrix from Logit Probabilities

Converts a vector of logit-transformed staying probabilities into a
row-stochastic movement matrix. When `FracOther` is supplied (multi-area
case), the off-diagonal mass for each row is distributed proportionally
across destination areas according to `FracOther`. When `FracOther` is
`NULL` (two-area case), a `2 × 2` matrix is constructed with the
remaining probability evenly split.

## Usage

``` r
.MarkovFrac(LogitProbs, FracOther = NULL, tol = 1e-10)
```

## Arguments

- LogitProbs:

  `numeric`. Logit-transformed staying probabilities, one per area.
  Back-transformed via
  [`ilogit()`](https://msetool.openmse.com/reference/logit.md) to give
  the diagonal entries.

- FracOther:

  `matrix` or `NULL`. Square matrix of relative movement probabilities
  among areas. Diagonal elements should be `NA` and are ignored. When
  `NULL` (default), a two-area matrix is constructed.

- tol:

  `numeric(1)`. Tolerance for the row-sum check. Default `1e-10`.

## Value

A square numeric matrix with `length(LogitProbs)` rows and columns. Rows
sum to 1 (verified to within `tol`).

## See also

[`.FitMovement2Area()`](https://msetool.openmse.com/reference/dot-FitMovement2Area.md),
[`.FitMovementMultiArea()`](https://msetool.openmse.com/reference/dot-FitMovementMultiArea.md)
