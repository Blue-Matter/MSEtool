# Numerical Settings for the Internal Surplus Production Model

Controls for [`FitSP()`](https://msetool.openmse.com/reference/FitSP.md)
and
[`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md)
with `Model = 'internal'`.

## Usage

``` r
SPControl(
  nSubStep = 4,
  nItF = 5,
  Fmax = 3,
  FPenalty = 1000,
  FoxTol = 0.001,
  CatchScale = c("mean", "none"),
  WarmStart = TRUE,
  nGrid = 12,
  GridFMSY = c(0.02, 1),
  GridMSY = c(0.2, 5),
  nRestart = 2,
  MinSD = 0.05,
  GradTol = 0.001,
  nNewton = 10,
  BoundTol = 0.01,
  Bounds = list(FMSY = c(0.005, 3), MSY = c(0.01, 100), Depletion = c(0.05, 1.5), Shape =
    c(0.2, 10)),
  nlminb = list(iter.max = 500, eval.max = 1000),
  Hessian = c("auto", "always", "never")
)
```

## Arguments

- nSubStep:

  Positive integer. Sub-steps per year used to integrate the biomass
  dynamics. Default `4`.

- nItF:

  Positive integer. Maximum Newton iterations used to solve the annual
  fishing mortality that produces the observed catch. Default `5`.

- Fmax:

  Positive number. Maximum annual fishing mortality. Default `3`.

- FPenalty:

  Non-negative number. Weight of the penalty on the squared log
  difference between observed and predicted catch, added to the negative
  log-likelihood. The difference is non-zero when the catch cannot be
  taken with `F <= Fmax`. Default `1000`.

- FoxTol:

  Positive number. `Shape` within `FoxTol` of `1` uses the Fox model.
  Default `1e-3`.

- CatchScale:

  Character. `'mean'` (default) rescales catch to a mean of `1` during
  fitting; `'none'` fits on the original scale.

- WarmStart:

  Logical. In
  [`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md),
  start each fit from the estimates of the previous management cycle?
  Default `TRUE`.

- nGrid:

  Positive integer. Number of `FMSY` and `MSY` values in the grid of
  starting values (`nGrid x nGrid` cells), used when there is no `Start`
  (or warm start) or the fit from it does not converge. The first fit
  starts from the cell with the lowest negative log-likelihood. Default
  `12`.

- GridFMSY:

  Numeric vector, length 2. Range of `FMSY` in the grid. Default
  `c(0.02, 1)`.

- GridMSY:

  Numeric vector, length 2. Range of `MSY` in the grid, as multiples of
  the mean catch. Default `c(0.2, 5)`.

- nRestart:

  Non-negative integer. Maximum number of additional fits, started from
  the next-best grid cells, when the fit from the best cell does not
  converge. Default `2`.

- MinSD:

  Positive number. Lower bound on an estimated index observation
  standard deviation (`IndexSD = 'estimate'`). Default `0.05`.

- GradTol:

  Positive number. A fit is converged when the Hessian of the negative
  log-likelihood is positive definite and, for each estimated
  (log-scale) parameter, the Newton step (the inverse Hessian times the
  gradient, the estimated distance to the optimum) is below `GradTol`.
  The gradient and Hessian are calculated exactly. Default `1e-3`.

- nNewton:

  Non-negative integer. Maximum number of Newton steps, with the exact
  gradient and Hessian, taken after
  [`stats::nlminb()`](https://rdrr.io/r/stats/nlminb.html) stops, used
  when the estimated distance to the optimum exceeds `GradTol`. Default
  `10`.

- BoundTol:

  Non-negative number. A fit with a log-scale parameter within
  `BoundTol` of a bound is not converged. Default `0.01`.

- Bounds:

  Named list of `c(lower, upper)` bounds on the estimated `FMSY`, `MSY`
  (as multiples of the mean catch), `Depletion`, and `Shape`. Elements
  not given keep their defaults: `FMSY = c(0.005, 3)`,
  `MSY = c(0.01, 100)`, `Depletion = c(0.05, 1.5)`,
  `Shape = c(0.2, 10)`.

- nlminb:

  List of `control` settings passed to
  [`stats::nlminb()`](https://rdrr.io/r/stats/nlminb.html).

- Hessian:

  Character. When to calculate the Hessian used for the standard errors:
  `'auto'` (default; when `Uncertainty = TRUE` in
  [`FitSP()`](https://msetool.openmse.com/reference/FitSP.md), or when
  [`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md)
  uses `FractileB`, `FractileF`, or `Diagnostics = 'full'`), `'always'`,
  or `'never'`.

## Value

A list of class `spcontrol`.

## See also

[`FitSP()`](https://msetool.openmse.com/reference/FitSP.md),
[`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md),
[`SpictControl()`](https://msetool.openmse.com/reference/SpictControl.md)
