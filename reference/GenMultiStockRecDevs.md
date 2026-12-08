# Generate Multi-Stock Recruitment Deviations

Generates projection recruitment deviations for the stocks of a
multi-stock operating model, with cross-stock correlation for stocks
whose historical deviations were supplied, and identical deviations for
stocks that share recruitment.

## Usage

``` r
GenMultiStockRecDevs(
  OM,
  TruncSD = NULL,
  silent = FALSE,
  overwrite = NULL,
  Correlated = OM@Control$CorrelatedRecDevs
)
```

## Arguments

- OM:

  An operating model object of class
  [om](https://msetool.openmse.com/reference/om-class.md).

- TruncSD:

  Numeric scalar or `NULL` (default). Number of standard deviations at
  which the log deviations are bounded, as in
  [`GenRecDevs()`](https://msetool.openmse.com/reference/GenRecDevs.md).
  `NULL` uses each stock's `SRR@TruncSD`.

- silent:

  `logical(1)` Display messages?

- overwrite:

  `logical`, length `nStock(OM)`, or `NULL` (default). Controls which
  stocks' `RecDevProj` are written. `NULL` overwrites every stock.
  Stocks with `overwrite = FALSE` keep their existing `RecDevProj` (e.g.
  user-supplied values) untouched, but their historical deviations still
  contribute to the estimated cross-stock correlation.

- Correlated:

  `NULL`, `TRUE`, or `FALSE`. Which stocks' projection deviations are
  correlated. Defaults to `OM@Control$CorrelatedRecDevs`. `NULL`
  correlates stocks whose historical deviations (`SRR@RecDevHist`) were
  supplied, e.g. by the user or imported from an assessment; `TRUE`
  correlates all stocks; `FALSE` correlates none.

## Value

The input `OM` object with `RecDevProj` populated for all stocks and
simulations (subject to `overwrite`).

## Details

The projection deviations of each stock have the marginal standard
deviation `SRR@SD`, lag-1 autocorrelation `SRR@AC`, and truncation
`TruncSD`, as for a single-stock operating model
([`GenRecDevs()`](https://msetool.openmse.com/reference/GenRecDevs.md)).
The historical deviations determine only the cross-stock correlation and
the starting point of the autocorrelated projection series.

Within each simulation, stocks whose historical deviations
(`SRR@RecDevHist[sim, ]`) are identical are treated as a single group:
one series is simulated for the group and copied to every member, so
linked stocks (e.g. a female/male pair sharing recruitment) stay
identical in the projection period.

Groups selected by `Correlated` are correlated using the correlation of
their historical log deviations. Historical deviations that are
generated from `SRR@SD` and `SRR@AC` are independent random draws, so by
default (`Correlated = NULL`) stocks with generated historical
deviations have independent projection deviations. The projection
deviations of a stock that is not correlated with any other stock, has
no identical stocks, and recruits in every time step are those generated
by
[`PopulateSRR()`](https://msetool.openmse.com/reference/PopulateSRR.md).

The AR(1) process runs on a unit-variance latent scale that carries the
cross-stock correlation:

\$\$ Z_t = \Phi Z\_{t-1} + \epsilon_t, \quad \epsilon_t \sim MVN(0,
\Sigma\_\epsilon) \$\$

where \\\Phi\\ is a diagonal matrix of lag-1 autocorrelation
coefficients (`SRR@AC`) and \\\Sigma\_\epsilon\\ is derived by
[`CalcInnovationCov()`](https://msetool.openmse.com/reference/CalcInnovationCov.md)
from the cross-stock correlation matrix. The latent series is
transformed to log deviations with standard deviation `SRR@SD`.

In seasonal operating models, one deviation is generated per calendar
year and applied to every recruiting time step in that year, so
`SRR@SD`, `SRR@AC`, and the cross-stock correlation (estimated from the
annual geometric means of the historical deviations) describe the annual
deviations. Seasons in which a stock's historical deviations are all
zero (no recruitment) have zero projection deviations.

## See also

[`GenRecDevs()`](https://msetool.openmse.com/reference/GenRecDevs.md),
[`CalcInnovationCov()`](https://msetool.openmse.com/reference/CalcInnovationCov.md),
[OMControl](https://msetool.openmse.com/reference/OMControl.md)

openMSE Technical Manual: [Recruitment
Deviations](https://docs.openmse.com/tech-life-history.html#sec-tech-recdevs)
