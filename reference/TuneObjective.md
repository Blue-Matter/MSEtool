# Specify the Objective and Constraints for Tuning an MP

`TuneObjective()` specifies the performance metric maximised by
[`TuneMP()`](https://msetool.openmse.com/reference/TuneMP.md);
`TuneConstraint()` a performance metric that must be at least `Min`
and/or at most `Max`.

## Usage

``` r
TuneObjective(
  PM,
  ...,
  Value = "Mean",
  Stocks = NULL,
  StockSummary = c("sum", "mean", "min", "max"),
  HistSummary = c("weighted", "pooled", "min", "max"),
  Hists = NULL,
  Name = NULL
)

TuneConstraint(
  PM,
  ...,
  Min = NULL,
  Max = NULL,
  Value = "Mean",
  Stocks = NULL,
  StockSummary = c("worst", "mean", "sum", "min", "max"),
  HistSummary = c("weighted", "pooled", "worst", "min", "max"),
  Hists = NULL,
  Name = NULL
)
```

## Arguments

- PM:

  A performance metric function (class `pm`, see
  [PM](https://msetool.openmse.com/reference/PM.md) and
  [`NewPM()`](https://msetool.openmse.com/reference/NewPM.md)), or its
  name.

- ...:

  Arguments passed to `PM`, e.g. `Ref`, `Years`, `Lim`.

- Value:

  `'Mean'` (default; `pm@Mean`), `'Stat'` (mean over simulations of
  `pm@Stat`), or a function of the `pm` object returning a Stock x MP
  matrix.

- Stocks:

  `NULL` (default, all) or the names of the stocks (complexes) to use.

- StockSummary:

  Character. How the metric is combined across stocks.

- HistSummary:

  Character. How the metric is combined across `Hist` objects.

- Hists:

  `NULL` (default, all) or the names or positions of the `Hist` objects
  the metric applies to.

- Name:

  Character. Label of the metric. Default is the name of `PM`.

- Min, Max:

  `NULL` or a number: minimum and maximum allowed values. At least one
  is needed.

## Value

A list of class `tunemetric`.

## Details

A metric is calculated for each `Hist` object and stock (or complex, see
[PM](https://msetool.openmse.com/reference/PM.md)) as `Value` of the
[pm](https://msetool.openmse.com/reference/pm-class.md) object returned
by `PM`, then combined across stocks (`StockSummary`) and across `Hist`
objects (`HistSummary`). `'worst'` requires the constraint to hold for
every stock (or `Hist`) separately; `'weighted'` averages with
`HistWeights`; `'pooled'` averages with weights proportional to the
number of simulations (equivalent to pooling the simulations of all
`Hist` objects).

## See also

[`TuneMP()`](https://msetool.openmse.com/reference/TuneMP.md),
[PM](https://msetool.openmse.com/reference/PM.md)

## Examples

``` r
TuneObjective(PM_Landings, Years = 2031:2050)
#> PM_Landings (objective): Mean across stocks: sum; across Hists: weighted
TuneConstraint(PM_SBSBMSY, Min = 0.6)
#> PM_SBSBMSY (constraint, >= 0.6): Mean across stocks: worst; across Hists:
#> weighted
TuneConstraint(PM_AAVY, Value = 'Mean', Max = 0.2)
#> PM_AAVY (constraint, <= 0.2): Mean across stocks: worst; across Hists: weighted
```
