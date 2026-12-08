# Calculate residual statistics for log-space index residuals

Computes standard deviation and lag-1 autocorrelation of log residuals
for a simulated index (`sim x year`).

## Usage

``` r
CalcResidualStats(LogResiduals, nSeasons = 1)
```

## Arguments

- LogResiduals:

  A numeric matrix or array with dimensions `sim x year`.

- nSeasons:

  Number of seasons in the array (default 1).

## Value

A data.frame with columns:

- `AC`: lag-1 autocorrelation between consecutive observations, or `NA`
  when fewer than two observations are available

- `SD`: standard deviation of residuals

- `NA_Season`: a list length `nSim` with each element containing integer
  vector indicating which (if any) seasons have NA values for all years

## Details

Seasons that are NA in every year are treated as seasons the index is
never observed in, and are dropped; the seasons they occupy are recorded
in `NA_Season` so
[`GenResiduals()`](https://msetool.openmse.com/reference/GenResiduals.md)
can reproduce the same pattern in the projection. The remaining values
are taken in time order, and `AC` is the lag-1 autocorrelation between
consecutive observations. For an index observed in a single season, that
is the year-to-year autocorrelation. This matches how
[`ApplyAC()`](https://msetool.openmse.com/reference/ApplyAC.md)
propagates the projection residuals, which steps from one observation to
the next.

`AC` may be negative, and is returned as estimated.

## See also

[`ApplyAC()`](https://msetool.openmse.com/reference/ApplyAC.md),
[`GenResiduals()`](https://msetool.openmse.com/reference/GenResiduals.md)
