# Populate Index Observation Error

Populate an
[indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
object by expanding CV, generating stochastic error arrays, applying
lag-1 autocorrelation, applying multiplicative bias, and populating
index years, across simulation replicates and years.

## Usage

``` r
PopulateIndexObs(Index, nSim, HistYears, ProjYears)
```

## Arguments

- Index:

  An
  [indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
  object. Used for both CPUE indices (`Obs@CPUE`) and
  fishery-independent survey indices (`Obs@Survey`).

- nSim:

  Integer. Number of simulation replicates.

- HistYears:

  Integer vector. Calendar years of the historical period.

- ProjYears:

  Integer vector. Calendar years of the projection period.

## Value

A populated
[indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
object.

## Details

If
[`EmptyObject()`](https://msetool.openmse.com/reference/EmptyObject.md)
returns `TRUE` for `Index`, the object is returned unchanged and no
population is performed.

Otherwise the following slots are populated in order:

- `CV` — expanded to a named `[nSim]` array.

- `TruncSD` — `NULL` is set to `3`.

- `AC` — expanded to a named `[nSim]` array. Accepted inputs: scalar
  applied to all simulations, length-2 vector `c(lower, upper)` for a
  per-simulation Uniform draw, or a vector of length `nSim` used
  directly. Values must be within (-1, 1), exclusive. Defaults to 0 (no
  autocorrelation).

- `Error` — if not supplied, generated from `CV`, `AC` and `TruncSD` by
  [`GenResiduals()`](https://msetool.openmse.com/reference/GenResiduals.md)
  across all historical and projection years, producing a named
  `[nSim x nYear]` array (see below). A user-supplied `Error` is
  validated and dimension names are applied; it is never transformed by
  `AC`, since it may already encode its own autocorrelation structure.

- `Ref` — generated as a lognormal draw from a CV, producing a named
  `[nSim]` reference level error array.

- `qInc` — expanded to a named `[nSim]` array (scalar, length-2 uniform
  range, or length-`nSim` vector); `NULL` if all values are 0.

- `Years` — if empty, defaults to all historical years (`HistYears`).

The following slots are used internally during the simulation and are
not populated here: `Beta`, `Selectivity`, `Type`, `Efficiency`.

### Generated index error

The log-errors follow a stationary AR(1) process

\$\$\log(\mathrm{Error}\_t) = \rho \\ \log(\mathrm{Error}\_{t-1}) +
\sqrt{1 - \rho^2} \\ \varepsilon_t\$\$

where \\\rho\\ is the per-simulation lag-1 autocorrelation (`AC`) and
the innovations \\\varepsilon_t\\ are normal, truncated at `TruncSD`
standard deviations. The innovation mean and standard deviation are set
so that \\\log(\mathrm{Error}\_t)\\ has standard deviation \\\sigma =
\sqrt{\log(1 + CV^2)}\\ and \\E\[\mathrm{Error}\_t\] = 1\\ for all
values of \\\rho\\.

## See also

[`PopulateObs()`](https://msetool.openmse.com/reference/PopulateObs.md),
[indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
