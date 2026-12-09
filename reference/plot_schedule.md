# Plot Biological and Gear Schedules

Line plots of an age-based schedule (selectivity, retention, discard
mortality, length, weight, maturity, natural mortality, fecundity)
against age, or (via `x = "Length"`) against length instead. By default,
each independent curve (the historical schedule, and each MP's
projection schedule for
[mse](https://msetool.openmse.com/reference/mse-class.md) objects) is
drawn for its own last available year only; pass `Years` to see more.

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
# \donttest{
OM <- SingleStockOM
pYear(OM) <- 10
Hist <- Simulate(OM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [697ms]
#> ✔ Initialized hist object [493ms]
#> ✔ Calculated equilibrium unfished conditions [472ms]
#> ✔ Calculated dynamic unfished conditions [26ms]
#> ✔ Optimized catchability (q) for final depletion [58ms]
#> ✔ Calculated MSY reference points [136ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [517ms]
#> ✔ Generated historical data [41ms]
#> ✔ `Simulate()` completed [2.7s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
PlotSelectivityCurve(Hist)

PlotMaturityCurve(Hist)


MSE <- Project(Hist, MPs = 'CurrentEffort')
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 1 MP ────────────────
#> ✔ Prepared projections [113ms]
#> ✔ [1/1] CurrentEffort [385ms]
#> ✔ `Project()` completed [587ms]
#> ℹ 1 assumption recorded. Use `Log(mse)` to view.
PlotRetentionCurve(MSE)

PlotWeightCurve(MSE, Sim = 2)

# }
```
