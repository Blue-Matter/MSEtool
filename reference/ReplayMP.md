# Replay the Decisions of an MP in an MSE

Runs a management procedure again on the data it received in each
management year of a projection, and returns the values behind each
decision with animations of how the advice developed over time.

## Usage

``` r
ReplayMP(
  MSE,
  MP = 1,
  Sim = 1,
  Stock = 1,
  Years = NULL,
  Status = c("SB", "B"),
  StatusAxis = Status[1],
  RefPoints = NULL,
  IndexCap = 1.5
)
```

## Arguments

- MSE:

  An [mse](https://msetool.openmse.com/reference/mse-class.md) object
  returned by
  [`Project()`](https://msetool.openmse.com/reference/Project.md).

- MP:

  Name or number of the MP in `MSE`.

- Sim:

  Simulation number.

- Stock:

  Name or number of the stock complex (`names(OM@Complexes)`; the stock
  name for a complex of one stock).

- Years:

  Management years to replay. `NULL` (default) replays every management
  year of the projection.

- Status:

  Biomass shown in the `Status` animation, relative to its equilibrium
  unfished level: `'SB'` (spawning biomass, `SB/SB0`), `'B'` (total
  biomass, `B/B0`), or both (default). `NULL` leaves out the `Status`
  animation.

- StatusAxis:

  Units of the right axis of the `Status` animation: `'SB'`
  (`SB/SBMSY`), `'B'` (`B/BMSY`), or `NULL` for no right axis. Defaults
  to the first of `Status`.

- RefPoints:

  `NULL` (default) or a named list of management reference points drawn
  as dashed lines in the `Status` animation. Each element is a single
  positive number named by its units, one of `'SB/SB0'`, `'SB/SBMSY'`,
  `'B/B0'`, and `'B/BMSY'`, e.g.
  `list(LRP = c('SB/SB0' = 0.2), TRP = c('SB/SBMSY' = 1))`. Values
  relative to `SBMSY` or `BMSY` are converted to the depletion axis with
  the operating model `SBMSY/SB0` or `BMSY/B0` of the simulation.

- IndexCap:

  For MPs that record an `IndexTarget` (e.g.
  [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md) and
  [`IndexTarget()`](https://msetool.openmse.com/reference/IndexMPs.md)),
  the `Index` animation starts in the historical year when the observed
  index last comes down to `IndexCap` times the largest `IndexTarget` of
  the index (the earliest such year over indices), so the target and
  control points stay visible. `Inf` shows the full series. Default
  `1.5`.

## Value

An object of class `mpreplay`: a list with `MP`, `Sim`, `Stock`, `Table`
(a `data.frame` with one row per management year: the replayed `Advice`,
the `Recorded` advice, and the values recorded by the MP), `Animations`
(a named list of `gganim` objects), and the management timing used by
[`ReplayPlot()`](https://msetool.openmse.com/reference/ReplayPlot.md):
`Timing` (a `data.frame` with the management `Year`, the last time step
of data available to the MP, `LastData`, the time step the advice is
calculated, `Calc`, and the last time step it applies to, `Last`),
`DataLag`, `Seasons`, `Boundaries`, the catch `Units`, the number of
stock complexes, `nComplex`, and `HCRSpec`, the specification units
recorded by the MP in each management year (`NULL` in years without).

## Details

Every management year up to the last of `Years` is run in order, so that
information an MP passes to its next call in `Advice@Misc` (e.g. the
starting values of
[`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md))
is the same as in the projection. For each management year, the data are
cut back to the years available to the MP in
[`Project()`](https://msetool.openmse.com/reference/Project.md)
(accounting for `DataLag`), the advice history to the years before the
management year, and the MP stored in `MSE` (with any arguments set by
[`SetMPArgs()`](https://msetool.openmse.com/reference/SetMPArgs.md) or
[`TuneMP()`](https://msetool.openmse.com/reference/TuneMP.md)) is run
again. The replayed advice is compared with the advice recorded in the
projection, and a warning lists the years where they differ, e.g. for
MPs that use `Data@Misc$DataOM`. `Data@Misc` holds the same values as in
the projection: on the first MP call the `Misc` of the conditioning data
(`OM@Data`, empty when interim advice precedes the MPs), and afterwards
the `Advice@Misc` of the previous call, with `Sim`, `FirstAdvice`,
`MPName`, `StockName`, `AdviceYear`, and `Interval`.

The animations have one frame per management year. They are `gganim`
objects: printing one renders it,
[`gganimate::animate()`](https://gganimate.com/reference/animate.html)
sets the speed and renderer, and
[`gganimate::anim_save()`](https://gganimate.com/reference/anim_save.html)
saves it.

- `Status` and `Catch`, for every MP.

- `Index`, `Biomass`, and `HCR`, from the values the MP records with
  [`RecordMP()`](https://msetool.openmse.com/reference/RecordMP.md).
  [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md),
  [`IndexTarget()`](https://msetool.openmse.com/reference/IndexMPs.md),
  and
  [`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md)
  record the indices (with their status and `IndexTarget`, or their
  fitted values), the harvest control rule, and the estimated `B/BMSY`
  ([`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md)).
  See [`RecordMP()`](https://msetool.openmse.com/reference/RecordMP.md)
  to add these to other MPs.

The columns of `Table` after `Recorded` are the `Values` and `TrialTAC`
recorded by the MP.

### Index plot

`Index` shows each index in its own panel. The orange bar is the status
over the `RecentYears` window, the arrow the projected status when
`TrendYears` is set, and the red lines the `IndexTarget` (solid) and the
harvest control rule control points (dashed). With `IndexCap`, the
panels start in the historical year when the index is closest to
`IndexCap` times its `IndexTarget`. The `HCR` point is the weighted mean
of `status / IndexTarget` over the indices, as used by the MP.

### Harvest control rule and specification units

The control points of a harvest control rule are applied to the MP's own
estimate of stock status: `B/BMSY` of the surplus production model for
[`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md),
and the index relative to `IndexTarget` for
[`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md) and
[`IndexTarget()`](https://msetool.openmse.com/reference/IndexMPs.md).
When the MP records how this status maps to the units in which managers
specify the rule (see
[`RecordSpec()`](https://msetool.openmse.com/reference/RecordMP.md) in
[`RecordMP()`](https://msetool.openmse.com/reference/RecordMP.md), and
the `HCRSpec` argument of these MPs), the `HCR` plot has a top axis in
those units, and the control points are named when `Names` is given.
[`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md)
records the mapping to `B/K` by default, with the `BMSY/K` of its fitted
model (`0.5` for the Schaefer model). The top axis is a fixed rescaling
of the status axis by the recorded mapping, the relationship the MP
assumes between its estimate and the specification units (e.g. that the
model `K` stands in for `SB0`). It is not calculated from the operating
model, so it does not vary between simulations or years with the true
relationship. Without a mapping, the `HCR` plot has the status axis
only.

### Operating model status on the HCR plot

The `HCR` plot marks the operating model status (open point) next to the
estimate used by the rule (orange point), on the status axis and on the
rule, when the status level or its specification units are an operating
model ratio (`SB/SB0`, `SB/SBMSY`, `B/B0`, or `B/BMSY`). The status axis
of
[`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md)
is `B/BMSY`, compared with the operating model `B/BMSY`. For
specification units, the operating model ratio is converted to the
status level with the inverse of the mapping, e.g. `SB/SB0` divided by
`Mult`. The operating model status is that of the year of the estimate:
the year of the recorded `Biomass` estimate, or else the last year of
data. The horizontal distance between the two points is the error of the
estimate, and the vertical distance its effect on the output of the
rule.

### Biomass plot

For MPs that record their estimated biomass
([`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md)),
`Biomass` shows the estimated `B/BMSY`, the estimate used by the harvest
control rule (orange point), and the operating model `B/BMSY`, with a
right axis in specification units when the MP records them. In years
when the model fit of
[`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md)
was not used (the fit failed or did not converge, or the advice was
otherwise set by `OnFail`), the last estimate of a non-converged fit is
shown as a red point, and the TAC as a red point in `Catch`; a red TAC
also marks a non-finite trial TAC, when the previous TAC is kept. The
`Converged`, `Fallback`, and `Constraint` columns of `Table` give the
reason, and
[`SPEstimates()`](https://msetool.openmse.com/reference/SPEstimates.md)
and `Log(MSE, type = 'warning')` the model diagnostics.

### Status and Catch plots

`Status` shows the operating model depletion (`SB/SB0` and `B/B0`, with
the equilibrium unfished `SB0` and `B0`, see `Status`) up to each
management year, the management reference points in `RefPoints`, and a
right axis in the operating model MSY units of `StatusAxis` (`SB/SBMSY`
or `B/BMSY`). The right axis is scaled by the median ratio of
`SBMSY/SB0` (or `BMSY/B0`) of the operating model over the years, and
applies to the depletion of the same biomass. For a complex of several
stocks (e.g. the two sexes of a stock), the biomass and its reference
point are each summed over the stocks before dividing: `SB/SB0` and
`SB/SBMSY` sum over the spawning stocks (the female stock of a two-sex
complex), and `B/B0` and `B/BMSY` over every stock in the complex, the
population that a surplus production model fitted to the complex's catch
and indices describes.

`Catch` shows the operating model landings, and the dead discards and
removals when there are dead discards (see
[`Landings()`](https://msetool.openmse.com/reference/catch_timeseries.md)),
summed over the fleets and the stocks of the complex, up to the year
before each management year. It also shows the TAC recorded in the
projection for each year up to the management year (including years
between management years and interim years), and the trial TAC and TAC
of each management year.

The operating model population of an index is the index-selected
population on the scale of the index (`Efficiency * NomIndex^Beta`, see
[`PlotIndexFit()`](https://msetool.openmse.com/reference/PlotIndexFit.md)),
shown up to the last time step of data available to the MP (accounting
for `DataLag`).

In seasonal OMs (`Seasons > 1`), the `Status` and `Catch` plots are
annual: depletion and MSY ratios use the biomass in the reference
season(s) of each calendar year (see
[`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md)),
the basis of the MSY reference points; catches are summed over the
seasons of each calendar year; and the TAC of a year is the annual TAC.
Both plots show the complete calendar years before each management year.
An index recorded by the MP on an annual basis (e.g. after
[`AnnualData()`](https://msetool.openmse.com/reference/AnnualData.md))
is compared with the operating model population averaged over the
seasons with observations in each year; an index recorded by time step
with the operating model population of each time step.

In the `Index`, `Biomass`, `Status`, and `Catch` plots, a light solid
line marks the end of the historical period and, when the OM has an
`MPStartYear` after the first projection year (with interim advice
before it), a light dashed line the year MPs are first applied.

[`ReplayPlot()`](https://msetool.openmse.com/reference/ReplayPlot.md)
(or [`plot()`](https://rdrr.io/r/graphics/plot.default.html)) draws the
panels of a single year together with the management timeline,
[`ReplayAnimate()`](https://msetool.openmse.com/reference/ReplayAnimate.md)
writes these figures to a GIF, and
[`ReplayPanels()`](https://msetool.openmse.com/reference/ReplayPanels.md)
returns the panels of a single year as separate `ggplot` objects.

The MP is run with the version of MSEtool currently loaded. Multi-stock
(`mmp`) MPs are not supported.

## See also

[`RecordMP()`](https://msetool.openmse.com/reference/RecordMP.md),
[`ReplayPlot()`](https://msetool.openmse.com/reference/ReplayPlot.md),
[`ReplayAnimate()`](https://msetool.openmse.com/reference/ReplayAnimate.md),
[`ReplayPanels()`](https://msetool.openmse.com/reference/ReplayPanels.md),
[`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md),
[`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md),
[`PPD()`](https://msetool.openmse.com/reference/PPD.md)

## Examples

``` r
# \donttest{
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [383ms]
#> ✔ Initialized hist object [261ms]
#> ✔ Calculated equilibrium unfished conditions [249ms]
#> ✔ Calculated dynamic unfished conditions [33ms]
#> ✔ Optimized catchability (q) for final depletion [29ms]
#> ✔ Calculated MSY reference points [49ms]
#> ✔ Calculated historical fishery dynamics [4ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [282ms]
#> ✔ Generated historical data [22ms]
#> ✔ `Simulate()` completed [1.4s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
MSE <- Project(Hist, 'IndexRate')
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 1 MP ────────────────
#> ✔ Prepared projections [44ms]
#> ✔ [1/1] IndexRate [873ms]
#> ✔ `Project()` completed [963ms]
#> ! 2 warnings, 1 assumption recorded. Use `Log(mse)` to view.
R <- ReplayMP(MSE, 'IndexRate', Sim = 1)
R$Table
#>    Year AdviceType       Advice     Recorded   IndexRatio HCRMultiplier
#> 1  2027        TAC  667.9572638  667.9572638 1.000000e+00  1.000000e+00
#> 2  2028        TAC  566.6701803  566.6701803 8.483629e-01  1.000000e+00
#> 3  2029        TAC  374.5137806  374.5137806 5.606852e-01  1.000000e+00
#> 4  2030        TAC  187.2568903  187.2568903 2.789228e-01  5.578455e-01
#> 5  2031        TAC   93.6284452   93.6284452 1.608060e-01  3.216121e-01
#> 6  2032        TAC   50.4292905   50.4292905 1.942907e-01  3.885815e-01
#> 7  2033        TAC   75.6439358   75.6439358 4.154114e-01  8.308229e-01
#> 8  2034        TAC  113.4659037  113.4659037 8.933763e-01  1.000000e+00
#> 9  2035        TAC  170.1988555  170.1988555 1.444369e+00  1.000000e+00
#> 10 2036        TAC  255.2982833  255.2982833 2.221321e+00  1.000000e+00
#> 11 2037        TAC  382.9474249  382.9474249 3.092992e+00  1.000000e+00
#> 12 2038        TAC  574.4211374  574.4211374 3.765386e+00  1.000000e+00
#> 13 2039        TAC  861.6317060  861.6317060 4.187314e+00  1.000000e+00
#> 14 2040        TAC 1292.4475591 1292.4475591 5.713460e+00  1.000000e+00
#> 15 2041        TAC 1938.6713386 1938.6713386 6.321107e+00  1.000000e+00
#> 16 2042        TAC 2908.0070079 2908.0070079 6.194136e+00  1.000000e+00
#> 17 2043        TAC 2776.7040349 2776.7040349 4.157009e+00  1.000000e+00
#> 18 2044        TAC 1388.3520175 1388.3520175 1.084656e+00  1.000000e+00
#> 19 2045        TAC  694.1760087  694.1760087 1.121371e-01  2.242742e-01
#> 20 2046        TAC  347.0880044  347.0880044 1.449460e-02  2.898920e-02
#> 21 2047        TAC  173.5440022  173.5440022 3.638291e-03  7.276583e-03
#> 22 2048        TAC   86.7720011   86.7720011 1.002091e-03  2.004183e-03
#> 23 2049        TAC   43.3860005   43.3860005 3.536430e-04  7.072860e-04
#> 24 2050        TAC   21.6930003   21.6930003 1.086786e-04  2.173572e-04
#> 25 2051        TAC   10.8465001   10.8465001 3.848084e-05  7.696168e-05
#> 26 2052        TAC    5.4232501    5.4232501 1.126182e-05  2.252364e-05
#> 27 2053        TAC    2.7116250    2.7116250 2.446293e-06  4.892586e-06
#> 28 2054        TAC    1.3558125    1.3558125 7.145547e-07  1.429109e-06
#> 29 2055        TAC    0.6779063    0.6779063 2.110653e-07  4.221305e-07
#> 30 2056        TAC    0.3389531    0.3389531 5.898033e-08  1.179607e-07
#>         PrevTAC     TrialTAC          TAC                            Constraint
#> 1   639.6542992 6.679573e+02  667.9572638 Trial TAC applied without constraint.
#> 2   667.9572638 5.666702e+02  566.6701803 Trial TAC applied without constraint.
#> 3   566.6701803 3.745138e+02  374.5137806 Trial TAC applied without constraint.
#> 4   374.5137806 1.039314e+02  187.2568903   Decrease capped at DeltaDown = 50%.
#> 5   187.2568903 3.454485e+01   93.6284452   Decrease capped at DeltaDown = 50%.
#> 6    93.6284452 5.042929e+01   50.4292905 Trial TAC applied without constraint.
#> 7    50.4292905 2.305343e+02   75.6439358     Increase capped at DeltaUp = 50%.
#> 8    75.6439358 5.967372e+02  113.4659037     Increase capped at DeltaUp = 50%.
#> 9   113.4659037 9.647769e+02  170.1988555     Increase capped at DeltaUp = 50%.
#> 10  170.1988555 1.483748e+03  255.2982833     Increase capped at DeltaUp = 50%.
#> 11  255.2982833 2.065987e+03  382.9474249     Increase capped at DeltaUp = 50%.
#> 12  382.9474249 2.515117e+03  574.4211374     Increase capped at DeltaUp = 50%.
#> 13  574.4211374 2.796947e+03  861.6317060     Increase capped at DeltaUp = 50%.
#> 14  861.6317060 3.816347e+03 1292.4475591     Increase capped at DeltaUp = 50%.
#> 15 1292.4475591 4.222229e+03 1938.6713386     Increase capped at DeltaUp = 50%.
#> 16 1938.6713386 4.137418e+03 2908.0070079     Increase capped at DeltaUp = 50%.
#> 17 2908.0070079 2.776704e+03 2776.7040349 Trial TAC applied without constraint.
#> 18 2776.7040349 7.245036e+02 1388.3520175   Decrease capped at DeltaDown = 50%.
#> 19 1388.3520175 1.679876e+01  694.1760087   Decrease capped at DeltaDown = 50%.
#> 20  694.1760087 2.806669e-01  347.0880044   Decrease capped at DeltaDown = 50%.
#> 21  347.0880044 1.768372e-02  173.5440022   Decrease capped at DeltaDown = 50%.
#> 22  173.5440022 1.341508e-03   86.7720011   Decrease capped at DeltaDown = 50%.
#> 23   86.7720011 1.670740e-04   43.3860005   Decrease capped at DeltaDown = 50%.
#> 24   43.3860005 1.577854e-05   21.6930003   Decrease capped at DeltaDown = 50%.
#> 25   21.6930003 1.978189e-06   10.8465001   Decrease capped at DeltaDown = 50%.
#> 26   10.8465001 1.694322e-07    5.4232501   Decrease capped at DeltaDown = 50%.
#> 27    5.4232501 7.994580e-09    2.7116250   Decrease capped at DeltaDown = 50%.
#> 28    2.7116250 6.821025e-10    1.3558125   Decrease capped at DeltaDown = 50%.
#> 29    1.3558125 5.951306e-11    0.6779063   Decrease capped at DeltaDown = 50%.
#> 30    0.6779063 4.647218e-12    0.3389531   Decrease capped at DeltaDown = 50%.
if (requireNamespace('gganimate', quietly = TRUE) && requireNamespace('gifski', quietly = TRUE))
  gganimate::animate(R$Animations$HCR, nframes = nrow(R$Table), fps = 2,
                     renderer = gganimate::gifski_renderer())
# }
```
