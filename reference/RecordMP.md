# Record the Calculations of an MP for ReplayMP()

`RecordMP()` stores the values behind the advice of a management
procedure so that
[`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md) can
show them. Call it inside the MP, before the advice is returned. It does
nothing unless the MP is being run by
[`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md), so it
has no effect on
[`Project()`](https://msetool.openmse.com/reference/Project.md).

## Usage

``` r
RecordMP(
  Values = NULL,
  TrialTAC = NULL,
  HCR = NULL,
  Index = NULL,
  Biomass = NULL,
  Unused = FALSE
)

RecordHCR(
  Est,
  Value,
  Ref = 1,
  ControlPointsIndex = NULL,
  ControlPointsRate = NULL,
  RampType = c("linear", "smooth"),
  Scale = 1,
  Fun = NULL,
  xlab = "Est / Ref",
  ylab = "HCR output",
  Spec = NULL
)

RecordSpec(Label = NULL, Mult = NULL, Fun = NULL, Names = NULL)

RecordIndex(
  Value,
  Years,
  Name = NULL,
  Smoothed = NULL,
  Fitted = NULL,
  Status = NULL,
  StatusYears = NULL,
  StatusTrend = NULL,
  TrendHorizon = 1,
  IndexTarget = NULL,
  ControlPointsIndex = NULL
)

RecordBiomass(
  Value = NULL,
  Years = NULL,
  Est = NULL,
  EstYear = NULL,
  Projected = NULL,
  ProjectedYears = NULL
)
```

## Arguments

- Values:

  Named list of single values (numbers, logicals, or text), added as
  columns of the `Table` returned by
  [`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md).

- TrialTAC:

  The TAC calculated by the MP before any constraint on the change in
  TAC is applied, shown as a cross in the `Catch` plot.

- HCR:

  The harvest control rule: the value returned by `RecordHCR()`.

- Index:

  The indices used by the MP: the value returned by `RecordIndex()`.

- Biomass:

  The estimated stock status used by the MP, in the units of the status
  level of the harvest control rule (e.g. `B/BMSY`): the value returned
  by `RecordBiomass()`.

- Unused:

  Logical. `TRUE` when the model of the MP was not used for the advice
  (e.g. a model fit failed), shown in red in the `Catch` and `Biomass`
  plots.

- Est, Ref:

  The status estimate and its reference level, as in
  [`HockeyStickHCR()`](https://msetool.openmse.com/reference/HockeyStickHCR.md).
  The decision is plotted at `Est / Ref`.

- Value:

  The output of the harvest control rule at `Est / Ref` (e.g. a
  multiplier of the TAC or of a target fishing mortality).

- ControlPointsIndex, ControlPointsRate, RampType:

  The control points and ramp of the harvest control rule, as in
  [`HockeyStickHCR()`](https://msetool.openmse.com/reference/HockeyStickHCR.md),
  used to draw the rule. For `RecordIndex()`, `ControlPointsIndex` are
  drawn as lines at `ControlPointsIndex * IndexTarget`.

- Scale:

  Multiplier of the harvest control rule drawn from the control points
  or `Fun` (e.g. `FTarget * FMSY` when `Value` is an `F`).

- Fun:

  For `RecordHCR()`, an optional function of `Est / Ref` returning the
  output of the harvest control rule, used to draw rules that are not a
  hockey stick. For `RecordSpec()`, an optional increasing function from
  `Est / Ref` to `Label` units, used in place of `Mult`.

- xlab, ylab:

  Axis labels of the `HCR` plot.

- Spec:

  Optional mapping of `Est / Ref` to the units in which the harvest
  control rule is specified by managers: the value returned by
  `RecordSpec()`. See Details, Specification units.

- Label:

  Name of the specification units (e.g. `'SB/SB0'` or `'B/K'`), the
  title of the top axis of the `HCR` plot.

- Mult:

  Multiplier from the status level of the harvest control rule
  (`Est / Ref`) to `Label` units. With neither `Mult` nor `Fun`,
  `RecordHCR()` uses `1`, and the `HCRSpec` argument of
  [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md),
  [`IndexTarget()`](https://msetool.openmse.com/reference/IndexMPs.md),
  and
  [`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md)
  the MP's own multiplier (`1`, or the model `BMSY/K` of
  [`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md)).

- Names:

  Optional names of the control points (e.g. `c('LRP', 'ThRP')`), one
  for each of `ControlPointsIndex`, shown next to the control points in
  the `HCR` plot; `NA` or `''` leaves a control point unnamed. `NULL`
  (default) shows no names.

- Years:

  Years of the values (`Data@Years`, or the years of the values of
  `Value`).

- Name:

  Names of the indices. Indices are matched by name to the indices of
  the operating model. `NULL` uses the column names of `Value`.

- Smoothed, Fitted:

  Optional smoothed or model-fitted index values, with the dimensions of
  `Value`.

- Status:

  Optional status of each index used by the MP.

- StatusYears:

  Years over which `Status` is calculated. `NULL` uses the last of
  `Years`.

- StatusTrend:

  Optional status of each index projected along a recent trend,
  `TrendHorizon` years after the last of `Years`.

- TrendHorizon:

  Years ahead of `StatusTrend`.

- IndexTarget:

  Optional target of each index.

- EstYear:

  Year of `Est` for `RecordBiomass()`, usually the year the advice
  applies to.

- Projected, ProjectedYears:

  Optional `B/BMSY` projected by the MP (e.g. to and from the advice
  year), and its years.

## Value

`RecordMP()`: `NULL`, invisibly. `RecordHCR()`, `RecordIndex()`, and
`RecordBiomass()`: a list for the matching argument of `RecordMP()`.
`RecordSpec()`: a list for the `Spec` argument of `RecordHCR()` or the
`HCRSpec` argument of
[`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md),
[`IndexTarget()`](https://msetool.openmse.com/reference/IndexMPs.md),
and
[`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md).

## Details

`RecordHCR()`, `RecordIndex()`, and `RecordBiomass()` describe the
harvest control rule, the indices, and the estimated biomass used by the
MP, for the `HCR`, `Index`, and `Biomass` arguments of `RecordMP()`.
`RecordSpec()` describes the units in which managers specify the harvest
control rule, for the `Spec` argument of `RecordHCR()`.

### Writing an MP for ReplayMP()

[`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md) runs
any single-stock MP stored in an
[mse](https://msetool.openmse.com/reference/mse-class.md) object again
in each management year, and shows the advice with the operating model
stock status (`Status`) and catch (`Catch`). The values recorded by
`RecordMP()` add to this:

- `Values` and `TrialTAC`: columns of the `Table`;

- `TrialTAC` and `Unused`: the trial TAC, and a TAC in red, in the
  `Catch` plot;

- `HCR`: the `HCR` plot, with the path of the decisions along the
  harvest control rule, and, with `Spec`, a top axis in the units in
  which the rule is specified (see Specification units);

- `Index`: the `Index` plot, with each index (matched by name to the
  indices of the operating model), its status, and its target;

- `Biomass`: the `Biomass` plot, with the estimated status and the
  operating model `B/BMSY`.

[`ReplayPlot()`](https://msetool.openmse.com/reference/ReplayPlot.md)
draws these plots for a single management year,
[`ReplayAnimate()`](https://msetool.openmse.com/reference/ReplayAnimate.md)
as an animation, and
[`ReplayPanels()`](https://msetool.openmse.com/reference/ReplayPanels.md)
returns them as separate `ggplot` objects.

Calling `RecordMP()` more than once in a call of the MP adds to the
record: `Values` are combined, and the other arguments replace those of
earlier calls.

A replayed MP gives the advice of the projection when the advice depends
only on `Data` (including what the MP passes to its next call in
`Advice@Misc`) and the random numbers set by
[`Project()`](https://msetool.openmse.com/reference/Project.md).
[`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md) warns
about the years in which the advice differs.

[`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md),
[`IndexTarget()`](https://msetool.openmse.com/reference/IndexMPs.md),
and
[`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md)
record their calculations with `RecordMP()`.

### Specification units

A harvest control rule is applied to the MP's own estimate of stock
status (e.g. `B/BMSY` of a surplus production model, or the index
relative to its target), while managers usually specify it in other
units (e.g. "limit at `0.2 SB0`, threshold at `0.4 SB0`").
`RecordSpec()` gives the mapping from the status level of the harvest
control rule (`Est / Ref`) to those units: `Label` names the units and
`Mult` (or `Fun`, any increasing function) converts the status level to
them.

The mapping is fixed: it is the relationship the MP assumes between its
estimate and the specification units (e.g. that an index is proportional
to `SB` and `IndexTarget` is the index at `SB0`, or that the surplus
production model's `K` stands in for `SB0`). It is not calculated from
the operating model, so it does not vary between simulations or years
with the true relationship (which depends on observation error,
catchability, selectivity, and the model fit). With a mapping, the `HCR`
plot of
[`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md) has a
top axis in `Label` units: the control points in the units in which the
rule was specified, if the MP's estimate were correct. When `Label` is
an operating model ratio (`'SB/SB0'`, `'SB/SBMSY'`, `'B/B0'`, or
`'B/BMSY'`), the `HCR` plot also marks the operating model status,
converted to the status level with the inverse of the mapping, next to
the estimate used by the rule.

For `RecordBiomass()`, `Value` is the estimated status (e.g. `B/BMSY`)
in each of `Years`, and `Est` the status used by the harvest control
rule, in the units of the status level of the harvest control rule.

## See also

[`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md),
[`ReplayPlot()`](https://msetool.openmse.com/reference/ReplayPlot.md),
[`ReplayAnimate()`](https://msetool.openmse.com/reference/ReplayAnimate.md),
[`ReplayPanels()`](https://msetool.openmse.com/reference/ReplayPanels.md),
[`HockeyStickHCR()`](https://msetool.openmse.com/reference/HockeyStickHCR.md)

## Examples

``` r
# an MP that sets the TAC from the recent index relative to a target
IndexRatioMP <- function(Data, Target = 1, 
                         ControlPointsIndex = c(0.2, 0.8, 1.4),
                         ControlPointsRate = c(0, 1, 1.4)) {
  Index   <- Data@Survey@Value[, 1]
  Years   <- Data@Years
  Recent  <- utils::tail(seq_along(Index), 3)
  Status  <- mean(Index[Recent], na.rm = TRUE)
  Mult    <- HockeyStickHCR(1, 
                            Est = Status, 
                            Ref = Target, 
                            ControlPointsIndex = ControlPointsIndex,
                            ControlPointsRate = ControlPointsRate)
  Catch   <- rowSums(Data@Landings@Value, na.rm = TRUE)
  Trial   <- mean(utils::tail(Catch, 5)) * Mult
  PrevTAC <- LastTAC(Data)
  TAC     <- ConstrainTAC(PrevTAC, Trial / PrevTAC, 
                          DeltaDown = c(0.01, 0.4), 
                          DeltaUp = c(0.01, 0.4),
                          TACRange = c(0, Inf))
  
  RecordMP(
    Values   = list(Status = Status, Multiplier = Mult),
    TrialTAC = Trial,
    HCR      = RecordHCR(Est = Status, Ref = Target, Value = Mult,
                         ControlPointsIndex = ControlPointsIndex,
                         ControlPointsRate = ControlPointsRate, 
                         xlab = 'Index / target', ylab = 'TAC multiplier',
                         # assumes Target is the index at 0.5 SB0
                         Spec = RecordSpec('SB/SB0', Mult = 0.5,
                                           Names = c('LRP', 'ThRP', NA))),
    Index    = RecordIndex(Index, Years, Name = Data@Survey@Name[1], Status = Status,
                           StatusYears = Years[Recent], IndexTarget = Target,
                           ControlPointsIndex = ControlPointsIndex)
  )
  Advice(TAC = TAC)
}
class(IndexRatioMP) <- 'mp'

# \donttest{
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [700ms]
#> ✔ Initialized hist object [518ms]
#> ✔ Calculated equilibrium unfished conditions [528ms]
#> ✔ Calculated dynamic unfished conditions [31ms]
#> ✔ Optimized catchability (q) for final depletion [60ms]
#> ✔ Calculated MSY reference points [108ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [558ms]
#> ✔ Generated historical data [46ms]
#> ✔ `Simulate()` completed [2.8s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
MSE  <- Project(Hist, list(IndexRatioMP = SetMPArgs(IndexRatioMP, Target = 0.5)))
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 1 MP ────────────────
#> ✔ Prepared projections [120ms]
#> ✔ [1/1] IndexRatioMP [1.7s]
#> ✔ `Project()` completed [1.9s]
#> ! 2 warnings, 1 assumption recorded. Use `Log(mse)` to view.
if (requireNamespace('gganimate', quietly = TRUE)) {
  R <- ReplayMP(MSE, 'IndexRatioMP')
  R$Table
  ReplayPlot(R, R$Table$Year[10])
  if (requireNamespace('gifski', quietly = TRUE))
    ReplayAnimate(R, fps = 2)
}
#> Drawing frames ■■■                                7% | ETA: 24s
#> Drawing frames ■■■■                              10% | ETA: 31s
#> Drawing frames ■■■■■■                            17% | ETA: 34s
#> Drawing frames ■■■■■■■■                          23% | ETA: 34s
#> Drawing frames ■■■■■■■■■                         27% | ETA: 33s
#> Drawing frames ■■■■■■■■■■■                       33% | ETA: 32s
#> Drawing frames ■■■■■■■■■■■■■                     40% | ETA: 29s
#> Drawing frames ■■■■■■■■■■■■■■■                   47% | ETA: 26s
#> Drawing frames ■■■■■■■■■■■■■■■■                  50% | ETA: 24s
#> Drawing frames ■■■■■■■■■■■■■■■■■■                57% | ETA: 21s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■              63% | ETA: 18s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■■■            70% | ETA: 15s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■■■■           73% | ETA: 13s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■■■■■■         80% | ETA: 10s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■■■■■■■■       87% | ETA:  7s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■     93% | ETA:  3s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■    97% | ETA:  2s
#> Drawing frames ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  100% | ETA:  0s
# }
```
