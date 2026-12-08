# Apply AR(1) autocorrelation to residuals

Applies AR(1) propagation to a numeric matrix of multiplicative
(normal-space) residuals (`sim x year`), respecting missing values
(NAs).

## Usage

``` r
ApplyAC(Resid, AC, LastError)
```

## Arguments

- Resid:

  Numeric matrix of multiplicative (normal-space) residuals, dimensions
  nSim x nYear.

- AC:

  Numeric vector of length nSim, autocorrelation coefficient per
  simulation (must be within -1 and 1, exclusive).

- LastError:

  Numeric vector of length nSim giving the starting value for the AR(1)
  recursion, in normal (natural) space — i.e. the last observed
  multiplicative residual.

## Value

Numeric matrix of same dimensions as `Resid` with autocorrelated
multiplicative (normal-space) residuals.

## Details

Autocorrelation is applied only across non-NA values within each
simulation. The recursion itself happens in log-space (the only space in
which it is valid), but both the input and the returned residuals are in
normal space.

## See also

[`GenResiduals()`](https://msetool.openmse.com/reference/GenResiduals.md),
[`CalcResidualStats()`](https://msetool.openmse.com/reference/CalcResidualStats.md)
