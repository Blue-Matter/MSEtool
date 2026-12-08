# Plot Biological and Gear Schedules

Line plots of an age-based schedule (selectivity, retention, discard
mortality, length, weight, maturity, natural mortality, fecundity)
against age, or (via `x = "Length"`) against length instead. By default,
each independent curve (the historical schedule, and each MP's
projection schedule for
[mse](https://msetool.openmse.com/reference/mse-class.md) objects) is
drawn for its own last available year only; pass `Years` to see more.

## Arguments

- object:

  An [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object (`om`
  objects are populated via
  [`PopulateOM()`](https://msetool.openmse.com/reference/PopulateOM.md)
  if not already), or – for the `*Curve()` functions only – a
  [stock](https://msetool.openmse.com/reference/stock-class.md)/[fleet](https://msetool.openmse.com/reference/fleet-class.md)
  object.

- Sim:

  Integer or `NULL` (default). Which simulation replicate to plot.
  `NULL` takes the median across all simulations, cell by cell, and adds
  a `probs` quantile ribbon behind it (unless `nSim == 1` or values
  constant across simulations.

- probs:

  Numeric vector of length 2. Lower and upper quantiles of the
  across-simulation ribbon drawn when `Sim = NULL`. Default
  `c(0.05, 0.95)`. Ignored when `Sim` is a specific replicate.

- byStock, byFleet:

  `TRUE`, `FALSE`, or `NULL`. Curves are never summed or averaged across
  stocks or fleets. `TRUE` facets by `Stock`/`Fleet`; `FALSE` draws each
  stock/fleet as its own colored line on the same panel. `byStock`
  defaults to `FALSE`. `byFleet` defaults to `NULL`, which facets when
  `object` has more than one fleet. When both stocks and fleets would
  need a color, the second variable is drawn with linetype, or faceted
  when linetype is used for year.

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

- Stocks:

  Character or numeric vector. Restrict the plot to specific stocks,
  either by name (matching
  [`StockNames()`](https://msetool.openmse.com/reference/Names.md)) or
  by index. Default `NULL` (all stocks).

- x:

  `"Age"` (default) or `"Length"`. `"Length"` projects the curve through
  the stock's `[Length()]` age-length key (`@ALK`) onto a length axis
  instead – e.g. `PlotWeightCurve(x = "Length")` gives the weight-length
  relationship, `PlotMaturityCurve(x = "Length")` gives
  maturity-at-length. Not meaningful for
  [`PlotLengthCurve()`](https://msetool.openmse.com/reference/PlotLength.md)
  itself (see
  [`PlotLength()`](https://msetool.openmse.com/reference/PlotLength.md);
  length-at-length is a trivial identity, and errors if requested). The
  length axis is always labelled in the stock's native `Length@Units`,
  independent of `units`.

## Value

A `ggplot` object.

## Details

[`PlotSelectivityCurve()`](https://msetool.openmse.com/reference/PlotSelectivity.md),
[`PlotRetentionCurve()`](https://msetool.openmse.com/reference/PlotRetention.md),
and
[`PlotDiscardMortalityCurve()`](https://msetool.openmse.com/reference/PlotDiscardMortality.md)
plot a single fleet-level gear curve (`[Fleet()]`'s
`Selectivity`/`Retention`/`DiscardMortality` sub-objects) on a chosen
`x` axis. For the projection period of
[mse](https://msetool.openmse.com/reference/mse-class.md) objects, these
reflect any change made by the MP via
[`Advice()`](https://msetool.openmse.com/reference/Advice.md) (see
[`VBiomass()`](https://msetool.openmse.com/reference/bio_timeseries.md),
which resolves the same effective curves). Each has a combining
counterpart –
[`PlotSelectivity()`](https://msetool.openmse.com/reference/PlotSelectivity.md),
[`PlotRetention()`](https://msetool.openmse.com/reference/PlotRetention.md),
[`PlotDiscardMortality()`](https://msetool.openmse.com/reference/PlotDiscardMortality.md)
– that arranges every plot available for that schedule into one figure.

[`PlotLengthCurve()`](https://msetool.openmse.com/reference/PlotLength.md),
[`PlotWeightCurve()`](https://msetool.openmse.com/reference/PlotWeight.md),
[`PlotMaturityCurve()`](https://msetool.openmse.com/reference/PlotMaturity.md),
[`PlotNaturalMortalityCurve()`](https://msetool.openmse.com/reference/PlotNaturalMortality.md),
and
[`PlotFecundityCurve()`](https://msetool.openmse.com/reference/PlotFecundity.md)
plot a single stock-level biological curve on a chosen `x` axis. Each
has a combining counterpart –
[`PlotLength()`](https://msetool.openmse.com/reference/PlotLength.md),
[`PlotWeight()`](https://msetool.openmse.com/reference/PlotWeight.md),
[`PlotMaturity()`](https://msetool.openmse.com/reference/PlotMaturity.md),
[`PlotNaturalMortality()`](https://msetool.openmse.com/reference/PlotNaturalMortality.md),
[`PlotFecundity()`](https://msetool.openmse.com/reference/PlotFecundity.md)
– that arranges every plot available for that schedule (the age-based
curve, the length-based curve when populated, and an age-size key where
one exists) into one figure.

## See also

[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md),
[`Stock()`](https://msetool.openmse.com/reference/Stock.md),
[`VBiomass()`](https://msetool.openmse.com/reference/bio_timeseries.md),
[`PlotSelectivity()`](https://msetool.openmse.com/reference/PlotSelectivity.md),
[`PlotRetention()`](https://msetool.openmse.com/reference/PlotRetention.md),
[`PlotDiscardMortality()`](https://msetool.openmse.com/reference/PlotDiscardMortality.md),
[`PlotLength()`](https://msetool.openmse.com/reference/PlotLength.md),
[`PlotWeight()`](https://msetool.openmse.com/reference/PlotWeight.md),
[`PlotMaturity()`](https://msetool.openmse.com/reference/PlotMaturity.md),
[`PlotNaturalMortality()`](https://msetool.openmse.com/reference/PlotNaturalMortality.md),
[`PlotFecundity()`](https://msetool.openmse.com/reference/PlotFecundity.md)

## Examples

``` r
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [471ms]
#> ✔ Initialized hist object [334ms]
#> ✔ Calculated equilibrium unfished conditions [363ms]
#> ✔ Calculated dynamic unfished conditions [21ms]
#> ✔ Optimized catchability (q) for final depletion [34ms]
#> ✔ Calculated MSY reference points [59ms]
#> ✔ Calculated historical fishery dynamics [29ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [320ms]
#> ✔ Generated historical data [25ms]
#> ✔ `Simulate()` completed [1.8s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
PlotSelectivityCurve(Hist)

PlotMaturityCurve(Hist)


# \donttest{
MSE <- Project(Hist, ExampleMPs())
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 3 MPs ───────────────
#> ✔ Prepared projections [82ms]
#> ✔ [1/3] CurrentEffort [760ms]
#> ✔ [2/3] CurrentCatch [992ms]
#> ✔ [3/3] AverageCatch [1.0s]
#> ✔ `Project()` completed [3.0s]
#> ! 2 warnings, 1 assumption recorded. Use `Log(mse)` to view.
PlotRetentionCurve(MSE)

PlotWeightCurve(MSE, Sim = 2)

# }
```
