# Set Seasonal R0 Using a Wrapped Normal Distribution

Distributes annual unfished recruitment (`AnnualR0`) across seasons
using a wrapped normal distribution, producing an `nSim x nSeason`
matrix of per-season R0 values that sum to `AnnualR0` for each
simulation.

## Usage

``` r
SetSeasonalR0(AnnualR0, Seasons, PeakSeason, Sigma, Years = NULL)
```

## Arguments

- AnnualR0:

  Numeric. Annual unfished recruitment. Accepted forms: a scalar (same
  value for all simulations), a numeric vector of length `nSim`, or an
  `nSim x 1` matrix. Per-season values sum to `AnnualR0` for each
  simulation.

- Seasons:

  Integer. Number of seasons per year (must match `OM@Seasons`).

- PeakSeason:

  Numeric. Season of peak recruitment. Doesn't need to be an integer;
  e.g. `3.5` places the peak midway between seasons 3 and 4. Passed as
  `mu` to
  [`WrappedNormal()`](https://msetool.openmse.com/reference/WrappedNormal.md).

- Sigma:

  Numeric. Spread of recruitment around the peak, in units of seasons.
  Smaller values concentrate recruitment; larger values spread it across
  the year. Passed as `sigma` to
  [`WrappedNormal()`](https://msetool.openmse.com/reference/WrappedNormal.md).

- Years:

  Optional numeric vector of year labels, e.g. from
  `Years(OM, 'Historical')`. If provided, the `Year` dimension of the
  returned matrix is named using the first `Seasons` elements
  (`Years[1:Seasons]`). If `NULL` (default), dimension names are
  omitted.

## Value

An `nSim x nSeason` numeric matrix of per-season R0 values. If `Years`
is supplied, `dimnames = list(Sim = 1:nSim, Year = Years[1:Seasons])`.

## Details

Seasonal recruitment is controlled entirely by `SRR@R0`: at unfished
equilibrium the stock-recruit relationship returns exactly `R0[m]`
recruits in season `m`. Setting `R0[m] = pi_m * AnnualR0` via this
function is therefore both necessary and sufficient to produce the
target seasonal recruitment pattern. Optionally call
[`AdjustSeasonalFecundity()`](https://msetool.openmse.com/reference/AdjustSeasonalFecundity.md)
afterwards to also concentrate reported seasonal spawning production in
the same seasons, reflecting the biological reality that fish only spawn
during certain months.

## See also

[`WrappedNormal()`](https://msetool.openmse.com/reference/WrappedNormal.md),
[`AdjustSeasonalFecundity()`](https://msetool.openmse.com/reference/AdjustSeasonalFecundity.md)
