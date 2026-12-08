# Settings for the SPiCT Surplus Production Model

Controls for [`FitSP()`](https://msetool.openmse.com/reference/FitSP.md)
and
[`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md)
with `Model = 'spict'`, which fit the stochastic surplus production
model in continuous time (SPiCT) with the `spict` package. `spict` is
not on CRAN; install it with `pak::pkg_install('DTUAqua/spict/spict')`.

## Usage

``` r
SpictControl(
  dteuler = 1,
  SeasonalCatch = FALSE,
  Robust = FALSE,
  Priors = list(),
  FixedDepletionCV = 0.01,
  stabilise = TRUE,
  optimiser = c("nlminb", "optim"),
  optimiser.control = list(iter.max = 500, eval.max = 1000),
  GradTol = 0.001,
  RestartK = c(10, 2),
  SDReport = c("auto", "always", "never"),
  getReportCovariance = FALSE,
  WarmStart = TRUE,
  Quiet = TRUE,
  Inp = list()
)
```

## Arguments

- dteuler:

  Positive number. Euler time step (years) of the model. Default `1`.
  With sub-annual catch (`SeasonalCatch = TRUE`), the time step is at
  most the catch interval.

- SeasonalCatch:

  Logical. Fit to the seasonal catch of seasonal `Data`
  (`Data@Seasons > 1`) rather than the annual total? Default `FALSE`.

- Robust:

  Logical. Use robust (mixture) observation error for the catch and
  indices (`robflagc`, `robflagi`)? Default `FALSE`.

- Priors:

  Named list of `spict` priors (e.g. `logalpha`, `logbeta`), each
  `c(mean, sd, use)` on the log scale. These are applied after, and
  replace, any priors set from the
  [`FitSP()`](https://msetool.openmse.com/reference/FitSP.md) arguments.

- FixedDepletionCV:

  Positive number. CV of the prior on the initial depletion when
  `EstDepletion = FALSE`. Default `0.01`.

- stabilise:

  Logical. Use the `spict` vague stabilising priors? Default `TRUE`.

- optimiser:

  Character. `'nlminb'` (default) or `'optim'`.

- optimiser.control:

  List of optimiser controls. Default
  `list(iter.max = 500, eval.max = 1000)`.

- GradTol:

  Positive number. Convergence tolerance on the Newton step; see
  Details. Default `1e-3`.

- RestartK:

  Numeric vector. Starting values of `K`, as multiples of the maximum
  catch, used for additional fits when a fit does not converge. `NULL`
  for no additional fits. Default `c(10, 2)`.

- SDReport:

  Character. When to run
  [`TMB::sdreport()`](https://rdrr.io/pkg/TMB/man/sdreport.html), which
  is needed for the standard errors: `'auto'` (default; when
  `Uncertainty = TRUE` in
  [`FitSP()`](https://msetool.openmse.com/reference/FitSP.md), or when
  [`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md)
  uses `FractileB`, `FractileF`, or `Diagnostics = 'full'`), `'always'`,
  or `'never'`.

- getReportCovariance:

  Logical. Passed to
  [`TMB::sdreport()`](https://rdrr.io/pkg/TMB/man/sdreport.html).
  Default `FALSE`.

- WarmStart:

  Logical. In
  [`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md),
  start each fit from the estimates of the previous management cycle?
  Default `TRUE`.

- Quiet:

  Logical. Suppress `spict` messages and warnings, recording warnings in
  the fit's `Log`? Default `TRUE`.

- Inp:

  Named list of any other `spict` `inp` elements. Applied last, so these
  replace any values set by
  [`FitSP()`](https://msetool.openmse.com/reference/FitSP.md) or the
  other arguments.

## Value

A list of class `spictcontrol`.

## Details

The model shape, initial depletion, index weighting, and priors are set
with the [`FitSP()`](https://msetool.openmse.com/reference/FitSP.md)
arguments (`Shape`, `EstShape`, `Depletion`, `EstDepletion`, `IndexSD`,
`IndexWeight`, `Priors`), which are converted to the equivalent `spict`
inputs:

- `EstShape = FALSE` fixes `n` at `Shape`; `EstShape = TRUE` estimates
  `n` with a lognormal prior, `Priors$Shape` if given, otherwise with
  median `Shape` and CV `ShapeCV`.

- `Depletion` is the starting value of the initial depletion
  (`logbkfrac`). With `EstDepletion = FALSE` it is held close to
  `Depletion` by a lognormal prior with CV `FixedDepletionCV`; with
  `EstDepletion = TRUE` it has the prior `Priors$Depletion`, if given.

- `IndexWeight` and, with `IndexSD = 'data'`, the relative index `CV`s
  set the `stdevfacI` scaling of each index observation's standard
  deviation. The standard deviation of each index is still estimated.

- `Priors$FMSY` sets a prior on the intrinsic growth rate, `FMSY * n`
  (with `n = Shape`), and `Priors$MSY` a prior on `m` (MSY).

- `Start` (or the warm start in
  [`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md))
  sets the starting values of `m` and `K`.

- Catch observations cannot be zero, so a year (or season) with zero
  catch is combined with the preceding catch observation (or the
  following one, before the first positive catch) into one observation
  of the total catch over the longer interval.

A fit is converged when the Hessian of the objective function is
positive definite and, for each estimated parameter, the Newton step
(the inverse Hessian times the gradient) is below `GradTol`. If the fit
does not converge, it is repeated from the default `spict` starting
values (when the first fit used `Start`) and then with the starting
value of `K` at each multiple of the maximum catch in `RestartK`, and
the converged fit with the lowest objective function value is used.

## References

Pedersen, M. W. and Berg, C. W. 2017. A stochastic surplus production
model in continuous time. Fish and Fisheries 18: 226-243.

## See also

[`FitSP()`](https://msetool.openmse.com/reference/FitSP.md),
[`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md),
[`SPControl()`](https://msetool.openmse.com/reference/SPControl.md)
