# Calculate Innovation Covariance Matrix for Multivariate AR(1)

Computes the innovation covariance matrix (\\\Sigma\_\epsilon\\) for a
multivariate AR(1) process given the stationary covariance matrix
(\\\Sigma_Z\\) and lag-1 autocorrelation coefficients (\\\phi\\).

## Usage

``` r
CalcInnovationCov(Sigma_Z, phi)
```

## Arguments

- Sigma_Z:

  Numeric covariance matrix (`nStock` x `nStock`) representing the
  stationary covariance of the process.

- phi:

  Numeric vector of length `nStock` containing lag-1 autocorrelation
  coefficients for each stock.

## Value

A numeric covariance matrix (`nStock` x `nStock`) representing the
innovation covariance (\\\Sigma\_\epsilon\\). Rows and columns
corresponding to inactive stocks (zero diagonal in `Sigma_Z`) are set to
zero.

## Details

The relationship used is:

\$\$ \Sigma\_\epsilon = \Sigma_Z - \Phi \Sigma_Z \Phi^T \$\$

where \\\Phi\\ is a diagonal matrix of autocorrelation coefficients.

Only stocks with positive stationary variance (active stocks) are
included in the computation. The result is embedded back into a full
zero matrix, so inactive stocks contribute no innovation variance.

The active submatrix is forced to be symmetric and positive
semi-definite. If negative eigenvalues are detected,
[`Matrix::nearPD()`](https://rdrr.io/pkg/Matrix/man/nearPD.html) is used
to find the nearest PSD matrix. After correction, the diagonal is capped
at the theoretical upper bound \\\sigma^2\_{Z,i}(1 - \phi_i^2)\\ to
prevent [`Matrix::nearPD()`](https://rdrr.io/pkg/Matrix/man/nearPD.html)
from inflating innovation variance beyond what is consistent with the
stationary distribution.

## See also

[`GenerateStockTargeting()`](https://msetool.openmse.com/reference/GenerateStockTargeting.md),
[`FitStockTargeting()`](https://msetool.openmse.com/reference/FitStockTargeting.md)

## Examples

``` r
Sigma_Z <- matrix(c(1, 0.5, 0.5, 1), 2, 2)
phi <- c(0.7, 0.6)

CalcInnovationCov(Sigma_Z, phi)
#>      [,1] [,2]
#> [1,] 0.51 0.29
#> [2,] 0.29 0.64

```
