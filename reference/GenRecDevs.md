# Generate Stock-Recruitment Deviations

Generate recruitment deviations for initial ages, historical years, and
projected years, with optional auto-correlation and truncation.

## Usage

``` r
GenRecDevs(
  SD = 0.2,
  AC = 0,
  TruncSD = 3,
  Ages = NULL,
  HistYears = NULL,
  ProjYears = NULL,
  nSim = 48,
  RecDevInit = NULL,
  RecDevHist = NULL,
  RecDevProj = NULL,
  Seed = NULL
)
```

## Arguments

- SD:

  Numeric vector of standard deviations for the log recruitment
  deviations. This is the marginal standard deviation of the generated
  series, after autocorrelation and truncation.

- AC:

  Numeric vector of lag-1 (annual) autocorrelation coefficients (0 = no
  autocorrelation). Must be within -1 and 1, exclusive.

- TruncSD:

  Numeric. Number of standard deviations at which the log deviations are
  bounded. Because the latent spread is widened to preserve the marginal
  standard deviation, the realised bound is somewhat wider than
  `TruncSD * SD`. Default `3`.

- Ages:

  An [`Ages()`](https://msetool.openmse.com/reference/Ages.md) object
  defining age classes.

- HistYears:

  Numeric vector of historical years.

- ProjYears:

  Numeric vector of projected years.

- nSim:

  Integer. Number of simulation replicates.

- RecDevInit:

  Optional array of initial age recruitment deviations.

- RecDevHist:

  Optional array of historical recruitment deviations.

- RecDevProj:

  Optional array of projected recruitment deviations.

- Seed:

  Optional seed. If supplied, each simulation's deviations are drawn
  from random number streams derived from `Seed` and the simulation
  number, so simulation `i` is the same for any `nSim`, and the
  projection deviations don't depend on the number of historical years.
  If `NULL` (default), the simulations are drawn in order from the
  current random number stream.

  `GenRecDevs()` generates recruitment deviations across initial ages,
  historical years, and projected years.

  If `RecDevInit`, `RecDevHist`, or `RecDevProj` are provided as
  non-NULL arrays, their non-`NA` entries will not be overwritten and
  are returned as-is. Individual `NA` entries (e.g. recent historical
  years not yet supported by data in an imported assessment) are
  generated in their place, chained via the same AR(1)/truncation
  process off the nearest known deviation.

  For seasonal models (more than one time step per year), one deviation
  is generated per calendar year and applied to every time step in that
  year, so `SD` and `AC` describe the annual deviations. The initial-age
  deviations are likewise shared by the cohorts that entered the
  population in the same calendar year
  (`HistYears[1] - (Age - min(Ages@Classes))`). Supplied non-`NA` values
  are kept, and `NA` time steps in a year with supplied values take that
  year's supplied deviation (the geometric mean of its positive values;
  zeros mark non-recruiting time steps).

## Value

A list with three elements:

- `RecDevInit`: Array of recruitment deviations for initial ages.

- `RecDevHist`: Array of recruitment deviations for historical years.

- `RecDevProj`: Array of recruitment deviations for projection years.

## See also

openMSE Technical Manual: [Recruitment
Deviations](https://docs.openmse.com/tech-life-history.html#sec-tech-recdevs)

## Examples

``` r
recdevs <- GenRecDevs(
  SD = 0.2,
  AC = 0.3,
  TruncSD = 3,
  Ages = Ages(10),
  HistYears = 2000:2020,
  ProjYears = 2021:2030,
  nSim = 5
)
```
