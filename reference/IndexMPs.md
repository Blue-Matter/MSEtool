# Empirical Index-Based Management Procedures

Management procedures that set a TAC from one or more relative abundance
indices (`Survey(Data)` or `CPUE(Data)`, or both).

## Usage

``` r
IndexRate(
  Data,
  Indices = NULL,
  IndexSource = "auto",
  IndexFreq = NULL,
  IndexWeight = NULL,
  CalibYears = 2,
  Smooth = TRUE,
  ENPMult = 0.3,
  RecentYears = 1,
  TrendYears = NULL,
  TrendHorizon = 1,
  IndexFactor = 1,
  IndexTarget = NULL,
  HCRControlPointsIndex = c(0, 0.5),
  HCRControlPointsRate = c(0, 1),
  Responsiveness = 1,
  DeltaDown = c(0.01, 0.5),
  DeltaUp = c(0.01, 0.5),
  TACRange = NULL,
  Allocation = NULL,
  TACType = c("Removals", "Landings"),
  IndexSeasons = NULL,
  tunepar = 1,
  HCRSpec = NULL,
  plot = FALSE
)

IndexTarget(
  Data,
  Indices = NULL,
  IndexSource = "auto",
  IndexFreq = NULL,
  IndexWeight = NULL,
  CalibYears = 5,
  Smooth = TRUE,
  ENPMult = 0.3,
  RecentYears = 1,
  TrendYears = NULL,
  TrendHorizon = 1,
  IndexTarget = NULL,
  HCRControlPointsIndex = c(0, 1, 2),
  HCRControlPointsRate = c(0, 1, 1.5),
  Responsiveness = 1,
  DeltaDown = c(0.01, 0.5),
  DeltaUp = c(0.01, 0.5),
  TACRange = NULL,
  Allocation = NULL,
  TACType = c("Removals", "Landings"),
  IndexSeasons = NULL,
  tunepar = 1,
  HCRSpec = NULL,
  plot = FALSE
)
```

## Arguments

- Data:

  A [data](https://msetool.openmse.com/reference/data-class.md) object.

- Indices:

  Character (matching `Name`) or integer vector selecting which columns
  of the chosen `IndexSource` to use. `NULL` (default) uses every index
  in `IndexSource`.

- IndexSource:

  Character. `'auto'` (default), or one or both of `'Survey'` and
  `'CPUE'`. `'auto'` uses the indices in `Data@Survey` if it has any
  positive observation, otherwise those in `Data@CPUE`, and warns once
  when the last `Survey` observation is more than 5 years older than the
  last `CPUE` observation. `'Survey'` or `'CPUE'` uses that slot, and
  `c('Survey', 'CPUE')` combines the indices of both into a single
  selection (`Survey` columns first, then `CPUE`). `Indices`,
  `IndexFreq`, `IndexWeight`, `IndexTarget` and `IndexSeasons` apply to
  the selected indices in that order; set `IndexSource` explicitly when
  these are given per index.

- IndexFreq:

  Non-negative integer vector, one per selected index. How often each
  index is available in the projection period (`1` = every year, `2` =
  every 2 years, `0` = not used). Historical values are always used.
  `NULL` (default) assumes every year.

- IndexWeight:

  Positive numeric vector, one per selected index, giving each index's
  weight in the weighted mean of `status / IndexTarget` over indices
  (and, in `IndexRate()`, of the per-index trial TAC). `NULL` (default)
  weights indices equally. Weights apply to the index relative to its
  target, so they are independent of the index units or scale.

- CalibYears:

  Positive integer. Number of most recent historical years used to
  calculate the catch-per-index rate (`IndexRate()`, default `2`) or the
  reference catch (`IndexTarget()`, default `5`). Clamped to the number
  of historical years available.

- Smooth:

  Logical. Whether to smooth each selected index with
  [`SmoothSeries()`](https://msetool.openmse.com/reference/SmoothSeries.md)
  before calculating its status and trend. `TRUE` (default). `FALSE`
  uses the observed index values. An index with fewer than 4 positive
  values, or for which the loess fit fails, is used unsmoothed.

- ENPMult:

  Fraction. Smoothing parameter for
  [`SmoothSeries()`](https://msetool.openmse.com/reference/SmoothSeries.md):
  the number of effective parameters is `length(index) x ENPMult`.
  Larger values mean less smoothing. Ignored when `Smooth = FALSE`.

- RecentYears:

  Positive integer. Number of most recent years averaged, per index, to
  obtain its current status. Years without an observation are ignored.
  `1` (default) uses only the terminal year.

- TrendYears:

  `NULL` (default) disables trend projection. Otherwise an integer
  `>= 2` giving the number of most recent years (per index) used to
  estimate a log-linear trend. The status is then projected forward
  `TrendHorizon` years along that trend before it is compared with
  `IndexTarget`, so a declining index is treated more cautiously than a
  stable one at the same level. In `IndexRate()` the projected status is
  used only in the harvest control rule; the trial TAC is always
  calculated from the current status.

- TrendHorizon:

  Positive number. Number of years the estimated trend is extrapolated
  forward; see `TrendYears`. Default `1`. Ignored when `TrendYears` is
  `NULL`.

- IndexFactor:

  Positive number. Multiplier on the calibrated catch-per-index rate.
  `1` (default) keeps the rate observed over `CalibYears`; e.g. `0.75`
  sets it 25% lower.

- IndexTarget:

  `NULL` (default), or a positive number (or vector, one per selected
  index) giving the target index level, in the units of the (annual)
  index. Each index's status is divided by its own target, and these
  ratios are averaged over indices with `IndexWeight`. When `NULL`,
  `Ref` on the selected `IndexSource` object (see
  [`IndicesData()`](https://msetool.openmse.com/reference/IndicesData.md))
  is used, and an index with no `Ref` uses its status at the end of the
  historical period: the historical index, smoothed as set by
  `Smooth`/`ENPMult`, averaged over the `RecentYears` ending in the last
  historical year with an observation. The target is fixed across
  management cycles. `HCRControlPointsIndex` is expressed as a fraction
  of `IndexTarget`. See Details for choosing a target.

- HCRControlPointsIndex:

  Numeric vector of at least 2 non-decreasing values: the control points
  of a hockey-stick harvest control rule, as fractions of `IndexTarget`
  (i.e. in units of `status / IndexTarget`). At or below the first
  control point the catch-per-index rate (`IndexRate()`) or reference
  catch (`IndexTarget()`) is multiplied by the first value of
  `HCRControlPointsRate`; at or above the last, by the last value; in
  between, the multiplier is interpolated linearly. See
  [`HockeyStickHCR()`](https://msetool.openmse.com/reference/HockeyStickHCR.md).

  - `IndexRate()`: default `c(0, 0.5)`. E.g. `c(0.2, 0.8)` with
    `HCRControlPointsRate = c(0, 1)` closes the fishery below 20% of
    `IndexTarget` and applies the full rate above 80%. `c(0, 0)` makes
    the multiplier `1` for any positive status, disabling the harvest
    control rule.

  - `IndexTarget()`: default `c(0, 1, 2)`. The multiplier applies to the
    reference catch, so the control points define the TAC as a function
    of `status / IndexTarget`.

- HCRControlPointsRate:

  Numeric vector, same length as `HCRControlPointsIndex`, giving the
  multiplier at each control point. Default `c(0, 1)` for `IndexRate()`
  and `c(0, 1, 1.5)` for `IndexTarget()`.

- Responsiveness:

  Positive number. Exponent applied to the proposed TAC ratio,
  `(trial TAC / previous TAC) ^ Responsiveness`, before
  `DeltaDown`/`DeltaUp` are applied. Values below `1` damp the change;
  `1` (default) applies it in full.

- DeltaDown, DeltaUp:

  Numeric vector, length 2 (`c(min, max)`). Limits on the fractional TAC
  change from the previous TAC, for decreases and increases
  respectively. Changes larger than `max` are capped at `max`; changes
  smaller than `min` leave the TAC unchanged. See
  [`ConstrainTAC()`](https://msetool.openmse.com/reference/ConstrainTAC.md).

- TACRange:

  Numeric vector, length 2 (`c(min, max)`). Absolute bounds on the TAC,
  applied after `DeltaDown`/`DeltaUp`. `NULL` (default) uses
  `c(0, 100 x max(annual catch in Data))`, with catch of type `TACType`,
  which in practice imposes no limit.

- Allocation:

  `NULL` (default), or a non-negative numeric vector of length `nFleet`
  giving the fraction of the TAC allocated to each fleet (normalised to
  sum to `1`). `NULL` returns a single stock-wide TAC, which the
  framework then splits across fleets using `FleetAllocation(OM)` (see
  [`Advice()`](https://msetool.openmse.com/reference/Advice.md)).

- TACType:

  Character. Whether the TAC applies to `'Removals'` (default; landings
  plus discards) or `'Landings'`. Sets the catch used for the
  catch-per-index rate (`IndexRate()`) or reference catch
  (`IndexTarget()`), for the previous TAC in the first management cycle
  (see
  [`LastTAC()`](https://msetool.openmse.com/reference/DataHelpers.md)),
  and for the default `TACRange`. See
  [`Advice()`](https://msetool.openmse.com/reference/Advice.md).

- IndexSeasons:

  Seasonal data only. `NULL` (default) averages each index over every
  season of the year. Otherwise an integer vector of seasons applied to
  every selected index, or a list with one element (integer vector, or
  `NULL` for every season) per selected index. See
  [`AnnualData()`](https://msetool.openmse.com/reference/AnnualData.md).
  Ignored when `Data@Seasons = 1`.

- tunepar:

  Positive number used to tune the MP (see
  [`TuneMP()`](https://msetool.openmse.com/reference/TuneMP.md)); larger
  values give higher catches. `1` (default) applies the MP as specified.
  It multiplies the catch-per-index rate (`IndexRate()`) or the
  reference catch (`IndexTarget()`).

- HCRSpec:

  `NULL` (default) or the value returned by
  [`RecordSpec()`](https://msetool.openmse.com/reference/RecordMP.md)
  (or a list of its arguments): the units in which the harvest control
  rule is specified, for the figures of
  [`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md) and
  `plot = TRUE`. `Mult` defaults to `1` (`status / IndexTarget` is the
  estimate in `Label` units). `NULL` labels the figures in
  `status / IndexTarget` only. See Details.

- plot:

  `TRUE` draws the figures of how the TAC was calculated from `Data`, or
  a character vector of figure names (`'Index'`, `'HCR'`, `'Catch'`)
  draws only those; see Details, Figure. Ignored when the MP is run by
  [`Project()`](https://msetool.openmse.com/reference/Project.md).
  Default `FALSE`.

## Value

An [advice](https://msetool.openmse.com/reference/advice-class.md)
object with `TAC` and `TACType` set, and `TACUnit` taken from
`Data@Landings@Units`. When figures are drawn, `Misc$Plots` holds them
as a named list of `ggplot` objects.

## Details

Both MPs estimate the current status of each selected index as its
(optionally loess-smoothed, see `Smooth`) value averaged over the
`RecentYears` most recent years. When `TrendYears` is set, that status
is projected forward `TrendHorizon` years along a log-linear trend
before it is compared with the index target. The status used by the
harvest control rule is the weighted mean, over indices, of
`status / IndexTarget`, with weights `IndexWeight`. Indices with no
status (all `NA` over the `RecentYears` window) are excluded from the
mean. Because each index is divided by its own target first, the scale
of an index does not affect its weight.

The harvest control rules of both MPs are expressed relative to
`IndexTarget`. With no `IndexTarget` or `Ref`, the target is the index
at the end of the historical period, which is not a biological reference
point: for a stock that is depleted at that time, the target is the
depleted level and the harvest control rule does not reduce the TAC
until the index falls further. Supply `IndexTarget` or `Ref` (e.g. the
index level corresponding to BMSY) to set the harvest control rule
relative to stock status.

The harvest control rule is applied to `status / IndexTarget`, which is
an estimate of the stock relative to whatever level `IndexTarget`
represents: when `IndexTarget` is the index expected at `SB0`, it
estimates `SB/SB0`. `HCRSpec` names these units for the figures of
[`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md) and
`plot = TRUE` (e.g. `RecordSpec('SB/SB0')`, or
`RecordSpec('SB/SB0', Mult = 0.4)` when `IndexTarget` is the index at
`0.4 SB0`), which then show a top axis in those units. The mapping is
fixed: it assumes the index is proportional to the stock and that
`IndexTarget` is at the stated level. The true relationship varies
between simulations and years and is not used; with units of an
operating model ratio (e.g. `SB/SB0`), the `HCR` plot of
[`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md) marks
the operating model status next to the estimate. `HCRSpec` does not
change the advice.

Each MP then calculates a trial TAC (see the sections below). If the
trial TAC is negative, infinite, or `NA`, the previous TAC
([`LastTAC()`](https://msetool.openmse.com/reference/DataHelpers.md)) is
kept. The proposed change from the previous TAC is raised to the power
`Responsiveness` and then constrained by
`DeltaDown`/`DeltaUp`/`TACRange`.

For seasonal data (`Data@Seasons > 1`), both MPs first aggregate `Data`
to calendar years with
[`AnnualData()`](https://msetool.openmse.com/reference/AnnualData.md):
catches are summed over seasons and each index is averaged over the
seasons in `IndexSeasons`. All arguments given in years (`CalibYears`,
`RecentYears`, `TrendYears`, `TrendHorizon`, `IndexFreq`) therefore
refer to calendar years, and the TAC is annual.

### Figure

With `plot = TRUE`, both MPs draw three figures of the calculation for
`Data`:

- `Index`: the selected indices (observed and smoothed), the
  `RecentYears` status window and status, the projected status when
  `TrendYears` is set, and `IndexTarget` with the harvest control rule
  control points;

- `HCR`: the harvest control rule as a function of
  `status / IndexTarget`, with the current status marked;

- `Catch`: the catch of type `TACType`, the `CalibYears` window and the
  calibrated mean (`IndexRate()`) or reference (`IndexTarget()`) catch,
  and the previous, trial, and final TAC.

The `Index` and `Catch` figures show the last 15 years, or more when
`CalibYears`, `RecentYears`, or `TrendYears` extend further back. Set
`plot` to some of the figure names to draw only those. The figures are
`ggplot` objects returned in `Misc$Plots` of the advice object. The
values used at each step, and whether `Responsiveness`,
`DeltaDown`/`DeltaUp`, or `TACRange` changed the trial TAC, are printed
to the console.

### IndexRate

`IndexRate()` fishes at a catch-per-index rate, so the TAC follows the
index.

The rate is the mean catch of type `TACType` (summed over fleets) over
the last `CalibYears` historical years divided by the mean unsmoothed
index over the same years, multiplied by `IndexFactor` and `tunepar`. A
hockey-stick harvest control rule
([`HockeyStickHCR()`](https://msetool.openmse.com/reference/HockeyStickHCR.md)),
evaluated at `status / IndexTarget`, scales the rate, and the trial TAC
is the scaled rate multiplied by the current (non-projected) status.

With the default control points (`HCRControlPointsIndex = c(0, 0.5)`,
`HCRControlPointsRate = c(0, 1)`) the full rate applies above half of
`IndexTarget`. Below half the target the rate falls linearly to zero, so
the trial TAC falls quadratically with the index.
`HCRControlPointsIndex = c(0, 0)` disables the harvest control rule, so
the trial TAC is `rate x current status` and `IndexTarget` has no
effect.

### IndexTarget

`IndexTarget()` sets the TAC to keep the index around `IndexTarget`.

The reference catch is the mean catch of type `TACType` (summed over
fleets) over the last `CalibYears` historical years, multiplied by
`tunepar`. A hockey-stick harvest control rule
([`HockeyStickHCR()`](https://msetool.openmse.com/reference/HockeyStickHCR.md)),
evaluated at `status / IndexTarget` (the `IndexWeight`-weighted mean of
each index's status divided by its `IndexTarget`), scales the reference
catch to give the trial TAC. With control points passing through
`(1, 1)`, the trial TAC is the reference catch when the index is at
`IndexTarget`. The trial TAC does not depend on the previous TAC, so TAC
changes do not accumulate while the index is away from `IndexTarget`.

With the default control points, the trial TAC as a fraction of the
reference catch is:

- `status / IndexTarget` below the target, so the TAC is proportional to
  the index and is zero only when the index is zero;

- increasing at half that slope above the target, capped at `1.5` from
  twice the target.

The index settles where the trial TAC equals the stock's production,
which is at `IndexTarget` only when the reference catch is sustainable
there. Tune `tunepar` (see
[`TuneMP()`](https://msetool.openmse.com/reference/TuneMP.md)) so that
the index fluctuates around `IndexTarget`.

## See also

[`Advice()`](https://msetool.openmse.com/reference/Advice.md),
[`CheckCatch()`](https://msetool.openmse.com/reference/CheckCatch.md),
[`LastTAC()`](https://msetool.openmse.com/reference/DataHelpers.md),
[`FilterTAC()`](https://msetool.openmse.com/reference/FilterTAC.md),
[`HockeyStickHCR()`](https://msetool.openmse.com/reference/HockeyStickHCR.md),
[`ConstrainTAC()`](https://msetool.openmse.com/reference/ConstrainTAC.md),
[`SmoothSeries()`](https://msetool.openmse.com/reference/SmoothSeries.md),
[data](https://msetool.openmse.com/reference/data-class.md),
[advice](https://msetool.openmse.com/reference/advice-class.md)

## Examples

``` r
# \donttest{
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [666ms]
#> ✔ Initialized hist object [502ms]
#> ✔ Calculated equilibrium unfished conditions [481ms]
#> ✔ Calculated dynamic unfished conditions [30ms]
#> ✔ Optimized catchability (q) for final depletion [59ms]
#> ✔ Calculated MSY reference points [124ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [531ms]
#> ✔ Generated historical data [44ms]
#> ✔ `Simulate()` completed [2.7s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
Data <- Hist@Data[[1]][[1]]
Adv <- IndexRate(Data, plot = TRUE)
#> 
#> ── IndexRate: TAC for 2027 = 668 
#> • Catch-per-index rate = mean removals 2025-2026 (670.3) / mean index (0.08923)
#>   = 7,513.
#> • Status = smoothed index averaged over 2026 = 0.08891.
#> • IndexTarget = 0.08891.
#> • Status / IndexTarget = 1: HCR multiplier = 1.
#> • Trial TAC = status x rate x multiplier = 668.
#> • Previous TAC = 639.7. Trial TAC applied without constraint. TAC = 668.



Adv@Misc$Plots$HCR

IndexTarget(Data, TrendYears = 5, plot = 'Index')
#> 
#> ── IndexTarget: TAC for 2027 = 818 
#> • Reference catch = mean removals 2022-2026 = 824.6.
#> • Status = smoothed index averaged over 2026 = 0.08891.
#> • Status projected 1 year(s) along the log-linear trend of the last 5 years =
#>   0.08821.
#> • IndexTarget = 0.08891.
#> • Status / IndexTarget = 0.9921: HCR multiplier = 0.9921.
#> • Trial TAC = reference catch x multiplier = 818.
#> • Previous TAC = 639.7. Trial TAC applied without constraint. TAC = 818.

#> 
#> ── A  `?MSEtool::advice-class()` Object ──
#> 
#> `TAC`: 818.0444922
#> `TACType`: "Removals"
#> `TACUnit`: "Biomass"
#> `Effort`: not specified
#> `EffType`: "Rel"
#> `Closure`: not specified
#> `Selectivity`: not specified
#> `Retention`: not specified
#> `DiscardMortality`: not specified
#> `BagLimit`: not specified
#> `LimitType`: "angler"
#> `ClosureMode`: "discard"
# }
```
