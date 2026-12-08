# Summarize Fitted/Estimated Index Observation Error Parameters

Tabulates the hyperstability (`Beta`), Beta fit diagnostics (`R2`,
`PValue`, `Status`), and residual (`SD`, `AC`, `nYears`) parameters
stored on each fleet's `CPUE`/`Survey`
[indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
object. Companion summary for
[`PlotIndexFit()`](https://msetool.openmse.com/reference/PlotIndexFit.md).

## Usage

``` r
IndexFitTable(
  object,
  type = c("CPUE", "Survey"),
  Fleets = NULL,
  Stocks = NULL,
  print = TRUE
)
```

## Arguments

- object:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- type:

  Character. One of `"CPUE"` or `"Survey"`.

- Fleets:

  Character vector. Restrict to these fleet names. Default `NULL` (all
  fleets with a populated `type` index).

- Stocks:

  Character vector. Restrict to these stock/complex names. Default
  `NULL` (all).

- print:

  Logical. Print a markdown table to console with
  [`cat()`](https://rdrr.io/r/base/cat.html)? Default `TRUE`.

## Value

returns the `data.frame`.

## Details

Each parameter may vary by simulation. When more than one distinct value
is present, the column reports `median [min, max]`; a single fixed value
is reported as-is. `R2` and `PValue` come from the per-simulation `Beta`
fit (`Misc$BetaFit`, see
[`EstimateBeta()`](https://msetool.openmse.com/reference/EstimateBeta.md))
and are `NA` where `Beta` was not freely estimated (fixed by the user or
`SimControl(EstimateBeta = FALSE)`). `Status` lists the distinct fit
outcomes across simulations (`"estimated"`, `"fixed_user"`,
`"fixed_insufficient_data"`, `"fixed_low_variance"`,
`"fixed_not_significant"`, `"fixed_bounds"`). `nYears` is the number of
years used in the fit. `Beta`, `R2`, `PValue`, and `Status` are placed
last since they're only meaningful when Beta estimation was attempted; a
column that is `NA` for every row (e.g. `R2`/ `PValue` when `Beta` was
fixed everywhere) is dropped from the result.

## See also

[`PlotIndexFit()`](https://msetool.openmse.com/reference/PlotIndexFit.md),
[`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md)
