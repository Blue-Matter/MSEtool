# Generate log-normally distributed multiplicative residuals with optional AR(1)-autocorrelation

Generate random, AR(1)-autocorrelated multiplicative (normal-space)
residuals for multiple simulations and years, lognormally distributed
with marginal standard deviation `SD` (in log-space) and autocorrelation
`AC`.

## Usage

``` r
GenResiduals(
  SD,
  AC,
  Years,
  nSim = NULL,
  TruncSD = 3,
  nSeasons = 1,
  NA_Season = list(),
  LastError = NULL,
  Seed = NULL
)
```

## Arguments

- SD:

  Numeric vector of length nSim giving the marginal standard deviation,
  in log-space, of the returned (AC-propagated) residuals.

- AC:

  Numeric vector of length nSim giving autocorrelation (must be within
  -1 and 1, exclusive).

- Years:

  Numeric vector of years for which residuals are generated.

- nSim:

  Optional integer number of simulations (defaults to length(SD)).

- TruncSD:

  Numeric scalar. Number of standard deviations at which the AR(1)
  innovations are truncated. `Inf` draws untruncated innovations. The
  innovation distribution is rescaled so the returned residuals keep the
  marginal standard deviation `SD`, autocorrelation `AC` and a mean of

  1.  With `AC` non-zero, a residual can exceed `TruncSD` marginal
      standard deviations, because each residual sums several truncated
      innovations.

- nSeasons:

  Number of seasons in the array (default 1).

- NA_Season:

  Optional. List length `nSim` with each element containing integer
  vector indicating which (if any) seasons have NA values for all years

- LastError:

  Optional numeric vector of length nSim giving the starting value for
  the AR(1) recursion, in normal space; i.e. the last observed
  multiplicative residual. `NA` (default) means no prior state

- Seed:

  Optional seed. If supplied, each simulation is drawn from its own
  random number stream derived from `Seed` and the simulation number, so
  simulation `i` is the same for any `nSim`. If `NULL` (default), the
  simulations are drawn in order from the current random number stream.

## Value

Numeric array of dimensions nSim x nYear containing multiplicative
(normal-space) lognormal residuals with AR(1) autocorrelation `AC`
applied.

## See also

[`ApplyAC()`](https://msetool.openmse.com/reference/ApplyAC.md),
[`CalcResidualStats()`](https://msetool.openmse.com/reference/CalcResidualStats.md)
