# Fit statistical properties of historical stock targeting

Estimates the covariance of log-targeting deviations from historical
targeting weights stored in `OM@StockTargeting@Targeting`, as produced
by
[`StandardizeEffort()`](https://msetool.openmse.com/reference/StandardizeEffort.md).

## Usage

``` r
FitStockTargeting(OM, tol = 1e-06, active_thresh = 0.1)
```

## Arguments

- OM:

  An operating model object
  ([om](https://msetool.openmse.com/reference/om-class.md)) with a
  populated `@StockTargeting@Targeting` array of dimension
  `[nSim, nStock, nFleet, nYearHist]`, as produced by
  [`StandardizeEffort()`](https://msetool.openmse.com/reference/StandardizeEffort.md).

- tol:

  `numeric(1)`. Tolerance below which targeting values are treated as
  zero for the purpose of covariance estimation. Default `1e-6`.

- active_thresh:

  `numeric(1)`. Minimum proportion of historical years with positive
  targeting weight for a stock-fleet combination to be included in
  covariance estimation (strictly greater than this value). Default
  `0.1`.

## Value

The input `OM` object with the following slots populated:

- `@StockTargeting@Mean`: temporal mean of log-targeting deviations,
  exponentiated to the natural scale. Array of dimension
  `[nSim, nStock, nFleet]`. Exactly 1 for inactive stocks.

- `@StockTargeting@Covariance`: stationary covariance matrix of
  log-targeting deviations, array of dimension
  `[nSim, nStock, nStock, nFleet]`. Rows and columns for inactive stocks
  are zero.

## Details

For each simulation, fleet, and year, the fleet-level log-effort is the
geometric mean of log-targeting weights over **active stocks at that
time step** (those with positive targeting weight):

\$\$ \log \hat{E}\_{f,t} = \frac{1}{\|\mathcal{A}\_{f,t}\|} \sum\_{s \in
\mathcal{A}\_{f,t}} \log T\_{s,f,t}, \quad \mathcal{A}\_{f,t} = \\s :
T\_{s,f,t} \> 0\\ \$\$

Stock targeting deviations are the multiplicative departures from this
fleet mean:

\$\$ \tilde{w}\_{s,f,t} = \log T\_{s,f,t} - \log \hat{E}\_{f,t} \$\$

The stationary covariance \\\Sigma_f\\ is estimated from
\\\tilde{w}\_{s,f,t}\\ across historical years for stocks that are
consistently active (positive targeting in strictly more than
`active_thresh` proportion of years). Element \\(\Sigma_f)\_{s,s'}\\
captures the co-variation in log-targeting deviations between stocks
\\s\\ and \\s'\\ for fleet \\f\\.

The function returns `OM` unchanged if `@Mean` and `@Covariance` are
already fully populated, or if `nStock == 1`.

## See also

[`StandardizeEffort()`](https://msetool.openmse.com/reference/StandardizeEffort.md),
[`GenerateStockTargeting()`](https://msetool.openmse.com/reference/GenerateStockTargeting.md)

openMSE Technical Manual: [Stock
Targeting](https://docs.openmse.com/tech-stock-targeting.html)
