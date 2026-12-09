# Create a Custom Performance Metric

Builds a [pm](https://msetool.openmse.com/reference/pm-class.md) object
from a data frame of per-simulation, per-year values, so any metric can
be used as a compatible performance metric (PM), e.g. as the objective
or a constraint in
[`TuneMP()`](https://msetool.openmse.com/reference/TuneMP.md).

## Usage

``` r
NewPM(df, Name, Caption = Name, Ref = NULL, Op = NULL, Years = NULL, OM = NULL)
```

## Arguments

- df:

  A data frame with columns `Sim`, `Stock`, `Year`, `MP`, and `Value`
  (and optionally `Period`; only `'Projection'` rows are used).

- Name:

  Character. Short name of the metric.

- Caption:

  Character. Description of the metric. Default `Name`.

- Ref:

  `NULL` (default) or the reference value compared with `Value` by `Op`.

- Op:

  `NULL` (default) or a comparison function, e.g. `` `>` ``. When given,
  `Prob` is, for each simulation, the proportion of years in which
  `Op(Value, Ref)` is `TRUE`, and `Mean` is `Prob` averaged over
  simulations; otherwise `Prob` is `NA` and `Mean` is `Stat` (the
  per-simulation mean `Value`) averaged over simulations.

- Years:

  `NULL` (default, all projection years) or the years to include.

- OM:

  `NULL`, or the [om](https://msetool.openmse.com/reference/om-class.md)
  object, to exclude interim years before `OM@MPStartYear`.

## Value

A [pm](https://msetool.openmse.com/reference/pm-class.md) object.

## Details

A custom PM function takes an
[mse](https://msetool.openmse.com/reference/mse-class.md) object,
calculates the metric (e.g. from
[`Landings()`](https://msetool.openmse.com/reference/catch_timeseries.md)
or [`SB_SBMSY()`](https://msetool.openmse.com/reference/relative_ref.md)
with `df = TRUE`), and returns `NewPM(...)`.

## See also

[PM](https://msetool.openmse.com/reference/PM.md),
[`TuneMP()`](https://msetool.openmse.com/reference/TuneMP.md)

openMSE Technical Manual: [Custom Performance
Metrics](https://docs.openmse.com/results-performance-metrics.html#sec-performance-custom)

## Examples

``` r
PM_MinSB <- function(object, Years = NULL) {
  df <- SB_SBMSY(object, df = TRUE, Reduce = FALSE)
  df <- df[df$Period == 'Projection', ]
  df <- dplyr::summarise(dplyr::group_by(df, Sim, Stock, MP),
                         Value = min(Value), Year = max(Year), .groups = 'drop')
  NewPM(df, Name = 'MinSB', Caption = 'P(min SB/SBMSY > 0.5)', Ref = 0.5, Op = `>`)
}
class(PM_MinSB) <- 'pm'
```
