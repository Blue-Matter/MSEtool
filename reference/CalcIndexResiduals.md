# Calculate log residuals for standardized index, fitting hyperstability (beta)

Computes log-scale residuals under the hyperstability model
`Observed_t = Efficiency * Simulated_t^Beta * exp(residual_t)` (Harley
et al. 2001). `Efficiency` is fit per simulation by log-linear
regression; `Beta` estimation (or fixing) is delegated to
[`EstimateBeta()`](https://msetool.openmse.com/reference/EstimateBeta.md).

## Usage

``` r
CalcIndexResiduals(
  ObservedIndex,
  SimulatedIndex,
  beta = NULL,
  MinPoints = 8,
  FitInd = NULL,
  alpha = 0.05
)
```

## Arguments

- ObservedIndex:

  Numeric vector of length nYear with observed index values.

- SimulatedIndex:

  Numeric matrix or array of dimensions nSim x nYear with simulated
  index values.

- beta:

  `NULL`, numeric scalar, or length-nSim vector. Passed through to
  [`EstimateBeta()`](https://msetool.openmse.com/reference/EstimateBeta.md).

- MinPoints:

  Integer. Passed through to
  [`EstimateBeta()`](https://msetool.openmse.com/reference/EstimateBeta.md).
  Default `8`.

- FitInd:

  Integer vector or `NULL`. Year positions to restrict fitting to (e.g.
  `Index_Obs@Years`). `NULL` (default) uses every non-NA, positive year.

- alpha:

  Numeric. Passed through to
  [`EstimateBeta()`](https://msetool.openmse.com/reference/EstimateBeta.md).
  Default `0.05`.

## Value

A list with elements:

- `LogResiduals`: matrix nSim x nYear of log residuals
  (`log(Observed) - fitted log(Observed)`)

- `Beta`: numeric vector length nSim, the fitted or supplied beta
  values.

- `Efficiency`: numeric vector length nSim, the fitted catchability `q`.

- `SE_Beta`, `CI_Lower`, `CI_Upper`, `R2`, `PValue`, `nPoints`,
  `Status`: fit diagnostics from
  [`EstimateBeta()`](https://msetool.openmse.com/reference/EstimateBeta.md),
  passed through unchanged.

## Details

`NA` or non-positive years are dropped before fitting. See
[`EstimateBeta()`](https://msetool.openmse.com/reference/EstimateBeta.md)
for when `Beta` is fixed at `1` rather than freely estimated.
