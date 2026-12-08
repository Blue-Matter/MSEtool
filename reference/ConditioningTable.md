# Summarize Observation Error Conditioned on Real Data

Tabulates the observation error statistics estimated from the real
fishery data in `OM@Data` (see
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)), one
block of rows per data series, with the value used to generate data in
the projection period and where it came from. With an
[mse](https://msetool.openmse.com/reference/mse-class.md) object, the
statistics realised by the historical data and by the data generated in
the projection period are added, so the two periods can be compared.

## Usage

``` r
ConditioningTable(object, type = NULL, Fleets = NULL, Complex = NULL)
```

## Arguments

- object:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- type:

  Character vector of data types to include: any of `"Landings"`,
  `"Discards"`, `"Effort"`, `"CPUE"`, `"Survey"`, `"LandingsAtAge"`,
  `"DiscardsAtAge"`, `"LandingsAtSize"`, `"DiscardsAtSize"`,
  `"SurveyAtAge"`, `"SurveyAtSize"`. Default `NULL` (all).

- Fleets:

  Character vector. Restrict to these fleet or survey names. Default
  `NULL` (all).

- Complex:

  Character vector. Restrict to these stock complexes
  (`names(object@OM@Complexes)`). Default `NULL` (all).

## Value

A `data.frame` with columns `Complex`, `Type`, `Fleet`, `Element` (the
stock or complex the data belong to), `Years` (first-last year and
number of years conditioned), `Statistic`, `Value`, `Source`, and, for
an [mse](https://msetool.openmse.com/reference/mse-class.md) object,
`Hist` and `Proj`. Returns `NULL` invisibly if no data series were
conditioned.

## Details

Each data series is compared with the operating model prediction of the
same quantity in the historical years that have observations. The
statistics are:

**Catch and effort** (`Landings`, `Discards`, `Effort`). The observation
model is \\C^{obs}\_t = b \\ C_t \\ \epsilon_t\\, where \\C_t\\ is the
operating model catch (or effort) and \\\epsilon_t\\ is lognormal with
mean 1.

- `Bias` (\\b\\): mean of \\C^{obs}\_t / C_t\\ over the conditioned
  years.

- `CV`: the coefficient of variation of \\\epsilon_t\\.

- `AC`: lag-1 autocorrelation of \\\log \epsilon_t\\. Projection errors
  are independent, so the value used is `0`.

**Indices** (`CPUE`, `Survey`). The observation model is \\I_t = q \\
N_t^\beta \\ \epsilon_t\\, where \\N_t\\ is the operating model biomass
or numbers selected by the index (see
[`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md)).

- `q` (`Efficiency`): fitted by log-linear regression and multiplied by
  the mean of \\\exp(\log \text{residual})\\, so the historical errors
  have mean 1.

- `Beta` (\\\beta\\): fixed at 1 or estimated (see
  [`EstimateBeta()`](https://msetool.openmse.com/reference/EstimateBeta.md)).

- `CV` and `AC`: from the standard deviation and lag-1 autocorrelation
  of the log residuals (see
  [`CalcResidualStats()`](https://msetool.openmse.com/reference/CalcResidualStats.md)).
  Projection errors are a lognormal AR(1) process with these values.

**Compositions**. Projected compositions are sampled around the expected
proportions \\e\_{t,b} \propto \hat{p}\_{t,b}
\exp(\mathrm{Shift}\_{t,b})\\, where \\\hat{p}\_{t,b}\\ is the operating
model proportion in bin \\b\\ (see
[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md)). For
each year with observations, the effective sample size is \\\hat{N}\_t =
\sum_b e\_{t,b}(1-e\_{t,b}) / \sum_b (p\_{t,b} - e\_{t,b})^2\\
(McAllister and Ianelli 1997), where \\p\_{t,b}\\ are the observed
proportions, capped at the number of fish sampled.

- `SampleSize`: number of fish sampled.

- `ESS`: effective sample size.

- `Shift AC` (time-varying `Shift` only; see
  [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md)):
  lag-1 autocorrelation of the scores of the yearly deviations on the
  `Shift` loading. `Value` is the AR(1) coefficient used for projection
  years, `Hist` the autocorrelation of the historical scores, and `Proj`
  that of the scores of the generated compositions on the same loading.

- `Shift AC noise 95%`: 95th percentile of the autocorrelation of the
  first principal component scores of compositions resampled with no
  time variation (around the constant `Shift` with each year's
  \\\hat{N}\_t\\; 100 replicates for up to 10 simulations). A `Hist`
  value above it indicates persistent deviations.

The columns are:

- `Value`: the value used to generate data in the projection period
  (median `[min, max]` across simulations when it varies).

- `Source`: `conditioned` (estimated from the real data), `user` (set on
  the `obs` object; it overrides the conditioned value), `fixed`, or
  `estimated`.

- `Hist` (`mse` only): the statistic realised by the historical data in
  the conditioned years.

- `Proj` (`mse` only): the statistic realised by the data generated in
  the projection period, calculated in the same way against the true
  operating model values of each simulation and management procedure.

For catch, effort and indices, the realised `CV` is
\\\sqrt{\exp(\sigma^2) - 1}\\, where \\\sigma\\ is the standard
deviation of the log ratio of the observed to the predicted value. For
compositions, the realised `ESS` is the mean \\\hat{N}\_t\\.

## References

McAllister, M.K. and Ianelli, J.N. 1997. Bayesian stock assessment using
catch-age data and the sampling-importance resampling algorithm.
Canadian Journal of Fisheries and Aquatic Sciences 54: 284-300.

## See also

[`PlotConditioning()`](https://msetool.openmse.com/reference/PlotConditioning.md),
[`ConditioningReport()`](https://msetool.openmse.com/reference/ConditioningReport.md),
[`IndexFitTable()`](https://msetool.openmse.com/reference/IndexFitTable.md)

## Examples

``` r
if (FALSE) { # \dontrun{
OM   <- Import("path/to/assessment")
Hist <- Simulate(OM)
ConditioningTable(Hist)

MSE <- Project(Hist, MPs = "refFCurr")
ConditioningTable(MSE, type = "Survey")
} # }
```
