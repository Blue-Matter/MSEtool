# Report of the Observation Error Conditioned on Real Data

Writes an HTML report with the
[`ConditioningTable()`](https://msetool.openmse.com/reference/ConditioningTable.md)
summary, a short description of how each statistic is calculated, and
the
[`PlotConditioning()`](https://msetool.openmse.com/reference/PlotConditioning.md)
figures of every conditioned data series.

## Usage

``` r
ConditioningReport(
  object,
  file = "Conditioning-Report.html",
  Sim = 1,
  MP = NULL,
  title = NULL,
  open = interactive(),
  silent = TRUE
)
```

## Arguments

- object:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object. With
  an [mse](https://msetool.openmse.com/reference/mse-class.md) object,
  the report also compares the data generated in the projection period
  with the historical data.

- file:

  Character. Path of the HTML file to write. Default
  `"Conditioning-Report.html"` in the working directory.

- Sim:

  Integer. Simulation shown in the figures. Default `1`.

- MP:

  Character. Management procedure shown in the figures
  ([mse](https://msetool.openmse.com/reference/mse-class.md) objects
  only). Default `NULL` (the first).

- title:

  Character. Report title. Default `NULL` uses the operating model name.

- open:

  Logical. Open the report in the browser? Default `TRUE` in interactive
  sessions.

- silent:

  Logical. Suppress messages from rendering? Default `TRUE`.

## Value

The path of the report, invisibly.

## Details

Requires the `rmarkdown` package and pandoc.

## See also

[`ConditioningTable()`](https://msetool.openmse.com/reference/ConditioningTable.md),
[`PlotConditioning()`](https://msetool.openmse.com/reference/PlotConditioning.md)

## Examples

``` r
if (FALSE) { # \dontrun{
OM   <- Import("path/to/assessment")
Hist <- Simulate(OM)
ConditioningReport(Hist)

MSE <- Project(Hist, MPs = "refFCurr")
ConditioningReport(MSE, file = "Conditioning-MSE.html")
} # }
```
