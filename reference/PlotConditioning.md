# Plot How Observation Error Was Conditioned on Real Data

Shows, for each real data series in `OM@Data`, how the observation error
statistics reported by
[`ConditioningTable()`](https://msetool.openmse.com/reference/ConditioningTable.md)
were calculated: the observed data against the operating model
prediction, the residuals, and the statistics estimated from them. With
an [mse](https://msetool.openmse.com/reference/mse-class.md) object, the
data generated in the projection period are added, to show whether they
keep the scale and error properties of the historical data.

## Usage

``` r
PlotConditioning(
  object,
  type = NULL,
  Fleets = NULL,
  Complex = NULL,
  Sim = 1,
  MP = NULL
)
```

## Arguments

- object:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- type:

  Character vector of data types to plot (see
  [`ConditioningTable()`](https://msetool.openmse.com/reference/ConditioningTable.md)).
  Default `NULL` (all).

- Fleets:

  Character vector. Restrict to these fleet or survey names. Default
  `NULL` (all).

- Complex:

  Character vector. Restrict to these stock complexes. Default `NULL`
  (all).

- Sim:

  Integer. Simulation to plot. Default `1`.

- MP:

  Character. Management procedure whose projection is plotted
  ([mse](https://msetool.openmse.com/reference/mse-class.md) objects
  only). Default `NULL` (the first).

## Value

A `patchwork` object for a single data series, otherwise a named list of
them. `NULL` invisibly if no data series were conditioned.

## Details

**Catch, effort and indices.** Four panels show the historical period:

- *Observed and predicted*: the observed data (filled points in the
  conditioned years) and the operating model prediction on the
  observation scale (`Bias` times the operating model catch or effort;
  `q` times the index-selected biomass or numbers to the power `Beta`).

- *Log residuals*: \\\log(\text{observed}/\text{predicted})\\ in the
  conditioned years, with \\\pm\\ one standard deviation and the `CV`
  and `AC` calculated from them.

- *Residual distribution*: histogram of the log residuals with the
  normal density of the same mean and standard deviation.

- *Lag-1 residuals*: each residual against the previous one; the slope
  of the line is the lag-1 autocorrelation `AC`.

With an [mse](https://msetool.openmse.com/reference/mse-class.md)
object, two more panels show the historical and projected data of `MP`
for simulation `Sim` with the true operating model values on the
observation scale, and the log residuals of both periods with the `CV`
and `AC` of each (the projection values are the median across
simulations).

**Compositions.** Two panels show the historical period, with the
classes of the data and one facet per stock when the composition covers
more than one:

- *Mean composition*: the observed proportions, the operating model
  proportions, and the operating model proportions multiplied by
  `exp(Shift)`, averaged over the conditioned years. Projected
  compositions are sampled around the operating model proportions
  multiplied by `exp(Shift)`.

- *Log residuals*: \\\log(p\_{t,b}/\hat{p}\_{t,b})\\ of observed to
  operating model proportions by year and class.

With an [mse](https://msetool.openmse.com/reference/mse-class.md)
object, a further panel compares the mean generated composition with the
operating model proportions with and without `Shift`.

## See also

[`ConditioningTable()`](https://msetool.openmse.com/reference/ConditioningTable.md),
[`ConditioningReport()`](https://msetool.openmse.com/reference/ConditioningReport.md),
[`PlotIndexFit()`](https://msetool.openmse.com/reference/PlotIndexFit.md)

## Examples

``` r
if (FALSE) { # \dontrun{
OM   <- Import("path/to/assessment")
Hist <- Simulate(OM)
PlotConditioning(Hist, type = "Survey")

MSE <- Project(Hist, MPs = "refFCurr")
PlotConditioning(MSE, type = "Landings")
} # }
```
