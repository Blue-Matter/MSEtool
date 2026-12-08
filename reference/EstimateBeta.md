# Estimate (or Fix) the Hyperstability Parameter Beta

Fits `Beta` per simulation by OLS regression of `log(Observed)` on
`log(Simulated)`, or returns a supplied fixed value.

## Usage

``` r
EstimateBeta(
  logObs,
  logSim,
  beta = NULL,
  MinPoints = 8,
  MinLogSD = 0.1,
  alpha = 0.05,
  Bounds = c(0.1, 3)
)
```

## Arguments

- logObs:

  Numeric vector, length n. `log(Observed)` for the years being fit
  (already subset to valid/fitted years).

- logSim:

  Numeric matrix, nSim x n. `log(Simulated)` for the same years, one row
  per simulation.

- beta:

  `NULL`, numeric scalar, or length-nSim vector. When `NULL` (default),
  `Beta` is estimated as described above. Otherwise the supplied
  value(s) are used directly (recycled to nSim) and no fitting or
  testing is performed (`Status = "fixed_user"`).

- MinPoints:

  Integer. Minimum usable years required before attempting a free fit.
  Default `8`.

- MinLogSD:

  Numeric. Minimum standard deviation of `log(Simulated)` (per
  simulation) required before attempting a free fit – guards against an
  unstable slope estimate from a near-flat nominal index. Default `0.1`.

- alpha:

  Numeric. Two-sided significance level for testing whether the fitted
  slope differs from `1`. Default `0.05`.

- Bounds:

  Numeric length 2. Lower/upper clamp applied to a significant, freely
  estimated `Beta`. Default `c(0.1, 3)`.

## Value

A list with elements, each numeric length nSim unless noted:

- `Beta`: the fitted or supplied `Beta`.

- `SE_Beta`: standard error of the OLS slope. `NA` unless
  `Status == "estimated"`.

- `CI_Lower`, `CI_Upper`: two-sided `1 - alpha` confidence interval on
  the OLS slope (pre-clamping). `NA` unless `Status == "estimated"` or
  `"fixed_bounds"`.

- `R2`: fit R-squared. `NA` unless `Status == "estimated"` or
  `"fixed_bounds"`.

- `PValue`: two-sided p-value for `Beta == 1`. `NA` unless
  `Status == "estimated"` or `"fixed_bounds"`.

- `nPoints`: scalar integer, the number of years used in the fit (`n`).

- `Status`: character. One of `"estimated"`, `"fixed_user"` (`Beta` was
  supplied), `"fixed_insufficient_data"` (`n < MinPoints`),
  `"fixed_low_variance"` (nominal index too flat to fit reliably),
  `"fixed_not_significant"` (slope not distinguishable from `1` at
  `alpha`), or `"fixed_bounds"` (significant slope clamped to `Bounds`).

## Details

When estimating, `Beta` is fixed at `1` when there isn't enough evidence
to distinguish it from `1`, or clamped to `[0.1, 3]` when the fit is
significant but extreme. The `Status` element records which of these
happened for each simulation, so callers can surface it rather than have
`Beta` silently fall back to `1`.
