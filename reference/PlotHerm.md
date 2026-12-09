# Plot Stock Transitions (Hermaphroditism)

Plots the fraction of individuals remaining in the `From` stock of each
[stocktransition](https://msetool.openmse.com/reference/stocktransition-class.md)
in `OM@Herm` (see
[`Herm()`](https://msetool.openmse.com/reference/Herm.md)), by age or by
length. Each `From -> To` pair is drawn as its own line. When the
operating model has no stock transitions, a message is printed and
`NULL` is returned invisibly.

## Usage

``` r
PlotHerm(
  object,
  Sim = NULL,
  Years = NULL,
  units = TRUE,
  x = c("Age", "Length"),
  probs = c(0.05, 0.95)
)
```

## Arguments

- object:

  An [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- Sim:

  Integer or `NULL` (default). Which simulation replicate to plot.
  `NULL` takes the median across all simulations, cell by cell, and adds
  a `probs` quantile ribbon behind it (unless `nSim == 1` or values
  constant across simulations.

- Years:

  Optional numeric vector, or `"all"`. Default `NULL` shows each
  independent curve's own last calendar year, labelled by year in the
  legend (legend dropped if the curve is constant over that year).
  `"all"` shows every available year. Both `NULL` and `"all"` collapse
  consecutive years with an identical curve to just the breakpoint
  years. A numeric vector shows exactly those years, uncompressed.

- units:

  Logical or a character unit string. `TRUE` (default) labels axes with
  the relevant `Units` slot (e.g. `Ages@Units`; also
  `Length@Units`/`Weight@Units` for
  [`PlotLengthCurve()`](https://msetool.openmse.com/reference/PlotLength.md)/
  [`PlotWeightCurve()`](https://msetool.openmse.com/reference/PlotWeight.md)).
  `FALSE` suppresses unit labelling. For
  [`PlotLengthCurve()`](https://msetool.openmse.com/reference/PlotLength.md)/[`PlotWeightCurve()`](https://msetool.openmse.com/reference/PlotWeight.md)
  only, a unit string (e.g. `"cm"`, `"kg"`) relabels *and rescales* the
  y-axis into that unit; an unconvertible unit is an error. No effect
  beyond the x-axis label for the unitless-proportion plots
  ([`PlotMaturityCurve()`](https://msetool.openmse.com/reference/PlotMaturity.md),
  [`PlotSelectivityCurve()`](https://msetool.openmse.com/reference/PlotSelectivity.md),
  etc.).

- x:

  `"Age"` (default) or `"Length"`. `"Length"` projects the at-age
  fraction onto the length classes of the `From` stock with its
  age-length key.

- probs:

  Numeric vector of length 2. Lower and upper quantiles of the
  across-simulation ribbon drawn when `Sim = NULL`. Default
  `c(0.05, 0.95)`. Ignored when `Sim` is a specific replicate.

## Value

A `ggplot` object, or `NULL` invisibly when `OM@Herm` is empty.

## See also

[`Herm()`](https://msetool.openmse.com/reference/Herm.md),
[stocktransition](https://msetool.openmse.com/reference/stocktransition-class.md)

## Examples

``` r
# \donttest{
PlotHerm(HermOM)

PlotHerm(HermOM, x = 'Length')

# }
```
