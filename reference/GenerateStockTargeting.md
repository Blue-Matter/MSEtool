# Generate Stochastic Stock Targeting Trajectories

Simulates stochastic stock-specific targeting multipliers for each fleet
using independent multivariate lognormal draws at each time step.

## Usage

``` r
GenerateStockTargeting(
  OM,
  Period = c("Historical", "Projection"),
  TruncSD = 2,
  n_recent = NULL,
  seed = 101
)
```

## Arguments

- OM:

  An operating model object
  ([om](https://msetool.openmse.com/reference/om-class.md)) containing a
  populated `@StockTargeting` slot with elements:

  - `@Mean`: geometric mean targeting weight on the natural scale (from
    [`FitStockTargeting()`](https://msetool.openmse.com/reference/FitStockTargeting.md)
    or user defined)

  - `@Covariance`: stationary covariance matrix of log-targeting
    deviations

- Period:

  Character string specifying which period to simulate:

  - `"Historical"`: assigns or replaces historical targeting values

  - `"Projection"`: appends simulated projection years

- TruncSD:

  `numeric(1)`. Number of standard deviations beyond which
  log-deviations are truncated. Prevents extreme targeting values when
  variance is high relative to the historical record length. Default
  `2`. Set to `Inf` to disable truncation.

- n_recent:

  `integer(1)`. For `Period = "Projection"` only: number of recent
  historical years used to determine whether a stock has been
  continuously inactive at the end of history (converted to time steps
  as `n_recent * OM@Seasons`, and capped to however much history is
  available). A stock with zero targeting weight throughout that window
  is treated as inactive and receives \\T\_{s,t} = 0\\ throughout the
  projection. Default `NULL`, which falls back to
  `OM@Control$StockTargeting$n_recent`, then to `5`.

- seed:

  `numeric(1)`. Combined with `OM@Seed` and the simulation number to
  seed each simulation's random number stream, keeping the draws
  independent from other stochastic processes. Default `101`.

## Value

The input `OM` object with updated `@StockTargeting@Targeting`.

Targeting is modelled in log-space as multivariate normal deviations at
each time step, centred at the bias-corrected historical log-mean:

\$\$ \boldsymbol{\delta}\_t \sim \mathrm{MVN}(\mathbf{0},\\ \Sigma_w)
\$\$

\$\$ T\_{s,t} = \exp\\\left(\mu_s^\* + \delta\_{s,t}\right) \$\$

where:

- \\T\_{s,t}\\ is the targeting multiplier for stock \\s\\ at time \\t\\

- \\\delta\_{s,t}\\ is the log-space deviation for stock \\s\\ at time
  \\t\\, drawn from the multivariate normal with mean zero and
  covariance \\\Sigma_w\\

- \\\Sigma_w\\ is the stationary covariance matrix of log-targeting
  deviations estimated by
  [`FitStockTargeting()`](https://msetool.openmse.com/reference/FitStockTargeting.md)

- \\\mu_s^\* = \bar{w}\_s - \tfrac{1}{2}\sigma^2\_{w,s}\\ is the
  lognormal bias correction for stock \\s\\, where \\\bar{w}\_s =
  \log(\texttt{Mean}\_s)\\ is the fitted log-scale mean from
  [`FitStockTargeting()`](https://msetool.openmse.com/reference/FitStockTargeting.md)
  and \\\sigma^2\_{w,s} = (\Sigma_w)\_{ss}\\ is the marginal variance.
  This ensures \\\mathrm{E}\[T\_{s,t}\] = \exp(\bar{w}\_s)\\, preserving
  the historical mean targeting level for each stock on the natural
  scale.

Deviations are truncated to \\\|\delta\_{s,t}\| \le \texttt{TruncSD}
\times \sigma\_{w,s}\\ to guard against extreme values when variance is
poorly estimated from short historical series. When variance is low,
truncation has little effect and simulated values stay close to the
historical mean, as intended.

Inactive stocks (zero marginal variance or non-finite mean in
`@StockTargeting@Mean`, or continuously inactive over the last
`n_recent` historical years when `Period = "Projection"`) receive
\\T\_{s,t} = 0\\ throughout.

## See also

[`FitStockTargeting()`](https://msetool.openmse.com/reference/FitStockTargeting.md),
[`StandardizeEffort()`](https://msetool.openmse.com/reference/StandardizeEffort.md)

openMSE Technical Manual: [Stock
Targeting](https://docs.openmse.com/tech-stock-targeting.html)

## Examples

``` r
# \donttest{
OM <- StandardizeEffort(MultiStockOM)
OM <- GenerateStockTargeting(OM, Period = "Projection", TruncSD = 2, n_recent = 5)
# }
```
