# Backtest Management Procedures over the Historical Period

`Backtest()` moves the end of the historical period of a
[hist](https://msetool.openmse.com/reference/hist-class.md) object back
to an earlier year. The historical years after `CurrentYear` become
projection years, so management procedures projected with
[`Project()`](https://msetool.openmse.com/reference/Project.md) start
from `CurrentYear` and their outcomes can be compared with the realised
historical dynamics.

## Usage

``` r
Backtest(Hist, CurrentYear, pYear = NULL)

RealisedMP(Hist)
```

## Arguments

- Hist:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) object
  returned by
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md). For
  `RealisedMP()`, either the original object or one returned by
  `Backtest()`.

- CurrentYear:

  Numeric. The new final historical year: a whole calendar year from the
  first historical year up to the current final historical year. For
  seasonal operating models all seasons of the years after `CurrentYear`
  are moved to the projection period.

- pYear:

  Optional number of projection years. Defaults to the number of years
  from `CurrentYear` to the end of the original projection period.
  Smaller values shorten the projection period; larger values are not
  allowed.

## Value

`Backtest()` returns a
[hist](https://msetool.openmse.com/reference/hist-class.md) object with
final historical year `CurrentYear`. `RealisedMP()` returns a function
of class `mp`.

## Details

`RealisedMP()` returns a management procedure that sets the realised
historical effort of each fleet in every time step. Projected alongside
other MPs from a backtested `hist` object, it reproduces the realised
historical dynamics, so the realised history can be compared with the
other MPs using the usual extractors, plots and performance metrics.

The backtested object keeps the realised values of the operating model
for the years moved to the projection period:

- Biological, fleet, spatial and catchability inputs keep their values
  for those years.

- The realised recruitment deviations of those years become the first
  projection recruitment deviations, followed by the original projection
  deviations.

- Simulated observations in those years use the stored historical
  observation errors, so the data generated under the realised
  management match the historical data. Composition data are sampled
  from the projected catch.

- The increase in index catchability (`qInc` of
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md))
  starts after the original final historical year.

Historical dynamics and historical data are cut at `CurrentYear`.
Observed data supplied in `OM@Data` for the years after `CurrentYear`
are removed, except for years after the original final historical year.
The life-history and exploitation observations are regenerated for
`CurrentYear`. TAC, effort and seasonal allocations that were derived
from the recent historical catch or effort are derived again from the
years up to `CurrentYear` when the object is projected. `MPStartYear`
and `InterimAdvice` are removed when `MPStartYear` is after the first
new projection year. The apical fishing mortality used by the reference
MPs (`Reference@MSY@Misc$FCurrent`) is recalculated for `CurrentYear`.
The other reference points are kept.

The operating model was conditioned on the full historical period, so
estimated quantities such as catchability, index calibration and
reference points include information from the years after `CurrentYear`.

`RealisedMP()` advises absolute effort, so the realised effort in a
projection time step is the advised effort after any implementation
error in the operating model. In projection years after the realised
period the effort of the last realised time step is kept.

## See also

[`Project()`](https://msetool.openmse.com/reference/Project.md),
[`Subset()`](https://msetool.openmse.com/reference/Subset.md)

## Examples

``` r
# \donttest{
OM <- SingleStockOM
nSim(OM) <- 4
Hist <- Simulate(OM)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 4 sims ──────────────────────
#> ✔ Populated OM [624ms]
#> ✔ Initialized hist object [73ms]
#> ✔ Calculated equilibrium unfished conditions [39ms]
#> ✔ Calculated dynamic unfished conditions [34ms]
#> ✔ Optimized catchability (q) for final depletion [123ms]
#> ✔ Calculated MSY reference points [216ms]
#> ✔ Calculated historical fishery dynamics [8ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [511ms]
#> ✔ Generated historical data [85ms]
#> ✔ `Simulate()` completed [2.0s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.

# history ends 10 years earlier; projection covers the realised years
BT <- Backtest(Hist, CurrentYear = CurrentYear(Hist) - 10, pYear = 10)

MSE <- Project(BT, MPs = list(Realised = RealisedMP(Hist),
                              CurrentCatch = CurrentCatch))
#> ── `Project()` · OM Single Stock - Single Fleet · 4 sims · 2 MPs ───────────────
#> ✔ Prepared projections [103ms]
#> ✔ [1/2] Realised [616ms]
#> ✔ [2/2] CurrentCatch [861ms]
#> ✔ `Project()` completed [1.8s]
#> ! 2 warnings, 1 assumption recorded. Use `Log(mse)` to view.
SBiomass(MSE)
#> # A tibble: 120 × 8
#>      Sim Stock                   Year Period     Value Variable Units MP        
#>    <dbl> <ord>                  <dbl> <chr>      <dbl> <chr>    <chr> <chr>     
#>  1     1 Example Albacore Stock  2007 Historical 6500. SBiomass t     Historical
#>  2     1 Example Albacore Stock  2008 Historical 6700. SBiomass t     Historical
#>  3     1 Example Albacore Stock  2009 Historical 6502. SBiomass t     Historical
#>  4     1 Example Albacore Stock  2010 Historical 5845. SBiomass t     Historical
#>  5     1 Example Albacore Stock  2011 Historical 4917. SBiomass t     Historical
#>  6     1 Example Albacore Stock  2012 Historical 3950. SBiomass t     Historical
#>  7     1 Example Albacore Stock  2013 Historical 2970. SBiomass t     Historical
#>  8     1 Example Albacore Stock  2014 Historical 2073. SBiomass t     Historical
#>  9     1 Example Albacore Stock  2015 Historical 1436. SBiomass t     Historical
#> 10     1 Example Albacore Stock  2016 Historical 1034. SBiomass t     Historical
#> # ℹ 110 more rows
# }
```
