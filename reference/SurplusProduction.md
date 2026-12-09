# Surplus Production Model Management Procedure

A model-based management procedure that fits a surplus production model
to the catch and one or more relative abundance indices with
[`FitSP()`](https://msetool.openmse.com/reference/FitSP.md), sets a
fishing mortality from the estimated stock status with a harvest control
rule, and projects the fitted model to calculate the TAC (or effort) for
the next management interval.

## Usage

``` r
SurplusProduction(
  Data,
  Indices = NULL,
  IndexSource = "auto",
  IndexFreq = NULL,
  IndexWeight = NULL,
  IndexSeasons = NULL,
  IndexUnits = c("Biomass", "Number"),
  CatchType = c("Removals", "Landings"),
  FitYears = NULL,
  MinIndexYears = 5,
  Model = c("internal", "spict"),
  Shape = 2,
  EstShape = FALSE,
  ShapeCV = 0.5,
  Depletion = 1,
  EstDepletion = FALSE,
  IndexSD = c("estimate", "data"),
  Priors = list(FMSY = c(0.2, 2)),
  Control = NULL,
  FTarget = 1,
  HCRControlPointsBiomass = c(0, 0.5),
  HCRControlPointsRate = c(0, 1),
  RampType = c("linear", "smooth"),
  FractileB = NULL,
  FractileF = NULL,
  tunepar = 1,
  AdviceYear = NULL,
  Interval = NULL,
  GapCatch = c("TAC", "LastCatch"),
  TACYears = c("mean", "first"),
  AdviceType = c("TAC", "Effort"),
  TACType = c("Removals", "Landings"),
  LandedFracYears = 3,
  Responsiveness = 1,
  DeltaDown = c(0.01, 0.5),
  DeltaUp = c(0.01, 0.5),
  TACRange = NULL,
  Allocation = NULL,
  OnFail = c("hold", "trend"),
  FallbackYears = c(2, 3),
  Diagnostics = c("min", "none", "full"),
  HCRSpec = NULL,
  plot = FALSE
)
```

## Arguments

- Data:

  A [data](https://msetool.openmse.com/reference/data-class.md) object.

- Indices, IndexSource, IndexFreq, IndexWeight, IndexSeasons:

  Index selection, as in
  [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md).
  `IndexWeight` is normalised to a mean of `1`.

- IndexUnits:

  Character vector of index `Units` to use: one or both of `'Biomass'`
  and `'Number'`. Indices with other units (including `'Recruitment'`)
  are excluded. Indices with no units are assumed to be in biomass.

- CatchType:

  Character. The catch the model is fitted to: `'Removals'` (landings
  plus discards, default) or `'Landings'`.

- FitYears:

  `NULL` (default) fits from the first year with catch data to the last
  data year. Otherwise a single number (fit to that many most recent
  years) or a vector of consecutive years. Missing catch after the first
  fitted year is set to `0`.

- MinIndexYears:

  Positive integer. Minimum number of years with index observations
  required to fit the model. Default `5`.

- Model:

  Character. The surplus production model: `'internal'` (default) or
  `'spict'`. See
  [`FitSP()`](https://msetool.openmse.com/reference/FitSP.md).

- Shape:

  Positive number. Shape parameter `n` (fixed value, or the median of
  its prior when `EstShape = TRUE`). Default `2` (Schaefer).

- EstShape:

  Logical. Estimate `Shape`? Default `FALSE`.

- ShapeCV:

  Positive number. CV of the lognormal prior on `Shape` when
  `EstShape = TRUE` and `Priors$Shape` is not given. Default `0.5`.

- Depletion:

  Positive number. Biomass in the first fitted year relative to `K`
  (fixed value, or starting value when `EstDepletion = TRUE`). Default
  `1`.

- EstDepletion:

  Logical. Estimate `Depletion`? Default `FALSE`.

- IndexSD:

  Character. `'estimate'` (default) estimates the observation standard
  deviation of each index; `'data'` calculates it from the index `CV` in
  `Data` (with `Model = 'spict'`, the `CV`s scale the estimated standard
  deviation; see
  [`SpictControl()`](https://msetool.openmse.com/reference/SpictControl.md)).
  See [`FitSP()`](https://msetool.openmse.com/reference/FitSP.md).

- Priors:

  Named list of lognormal priors, each `c(median, CV)`, on any of
  `FMSY`, `MSY` (in catch units), `Depletion`, and `Shape`. A prior on a
  fixed parameter is ignored. Default `list(FMSY = c(0.2, 2))`, a vague
  prior that keeps the `FMSY` estimate away from zero when the data
  contain little information on productivity.
  [`list()`](https://rdrr.io/r/base/list.html) uses no priors.

- Control:

  An [`SPControl()`](https://msetool.openmse.com/reference/SPControl.md)
  (`Model = 'internal'`) or
  [`SpictControl()`](https://msetool.openmse.com/reference/SpictControl.md)
  (`Model = 'spict'`) list. `NULL` (default) uses the defaults of the
  selected model.

- FTarget:

  Positive number. Target fishing mortality as a fraction of the
  estimated `FMSY`. Default `1`.

- HCRControlPointsBiomass:

  Numeric vector (length `>= 2`, non-decreasing). Harvest control rule
  control points in units of `B/BMSY`. Default `c(0, 0.5)`: fishing
  mortality declines linearly from the target at `0.5 BMSY` to zero at
  `B = 0`.

- HCRControlPointsRate:

  Numeric vector, the same length as `HCRControlPointsBiomass`.
  Multipliers of the target fishing mortality at each control point.
  Default `c(0, 1)`.

- RampType:

  Character. `'linear'` (default) or `'smooth'`; see
  [`HockeyStickHCR()`](https://msetool.openmse.com/reference/HockeyStickHCR.md).

- FractileB, FractileF:

  `NULL` (default) uses the point estimates of `B/BMSY` and `FMSY`.
  Otherwise a probability in `(0, 1)`; e.g. `0.35` uses the 35th
  percentile. See Details, step 3.

- tunepar:

  Positive number. Multiplier of the target fishing mortality used to
  tune the MP. Default `1`.

- AdviceYear:

  `NULL` (default) or the calendar year the advice first applies in.
  `NULL` uses `Data@Misc$AdviceYear` (set during a projection), else the
  year after the last data year.

- Interval:

  `NULL` (default) or the number of years the advice applies for. `NULL`
  uses `Data@Misc$Interval` (set during a projection), else `1`.

- GapCatch:

  Character. Catch assumed in the years between the last data year and
  `AdviceYear`: `'TAC'` (default; the TAC in force, see
  [`LastTAC()`](https://msetool.openmse.com/reference/DataHelpers.md),
  converted to `CatchType`) or `'LastCatch'` (the catch in the last
  fitted year).

- TACYears:

  Character. `'mean'` (default; mean catch over the `Interval` years) or
  `'first'` (catch in the first year).

- AdviceType:

  Character. `'TAC'` (default) or `'Effort'`.

- TACType:

  Character. `'Removals'` (default) or `'Landings'`. See
  [`Advice()`](https://msetool.openmse.com/reference/Advice.md).

- LandedFracYears:

  Positive integer. Number of most recent data years used to calculate
  the landed fraction of the removals, used when `TACType` differs from
  `CatchType`. Default `3`.

- Responsiveness:

  Positive number. The change in advice is
  `exp(log(new / previous) * Responsiveness)`. Default `1`.

- DeltaDown, DeltaUp:

  Numeric vectors, length 2 (`c(min, max)`). Minimum and maximum
  fractional decrease (`DeltaDown`) and increase (`DeltaUp`) in the
  advice between management cycles. Changes smaller than the minimum are
  set to zero; see
  [`ConstrainTAC()`](https://msetool.openmse.com/reference/ConstrainTAC.md).

- TACRange:

  Numeric vector, length 2. Absolute bounds on the TAC. `NULL` (default)
  uses `c(0, 100 * max(catch))`. Ignored for effort.

- Allocation:

  `NULL` (default), or a non-negative numeric vector of length `nFleet`
  giving the fraction of the TAC allocated to each fleet (normalised to
  sum to `1`). See
  [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md).
  Ignored for effort.

- OnFail:

  Character. `'hold'` (default) or `'trend'`; see Details.

- FallbackYears:

  Positive integer vector, length 2. Recent and preceding window lengths
  (years) for `OnFail = 'trend'`. Default `c(2, 3)`.

- Diagnostics:

  Character. Information stored in `Advice@Misc$SurplusProduction`:
  `'min'` (default; the parameter estimates, a one-row summary, and a
  table of the indices used, used by
  [`SPEstimates()`](https://msetool.openmse.com/reference/SPEstimates.md)),
  `'none'` (the parameter estimates only, used to start the next fit),
  or `'full'` (also the `spfit` object, without `Prep` and `Spict`; see
  [`FitSP()`](https://msetool.openmse.com/reference/FitSP.md)). When the
  advice is set by `OnFail`, `'min'` is used. See Details, Diagnostics.

- HCRSpec:

  `NULL` (default) or the value returned by
  [`RecordSpec()`](https://msetool.openmse.com/reference/RecordMP.md)
  (or a list of its arguments): the units in which the harvest control
  rule is specified, used to label the figures of
  [`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md) and
  `plot = TRUE`. `NULL` labels them as `B/K`. See Details, Harvest
  control rule units.

- plot:

  `TRUE` draws the figures of how the advice was calculated from `Data`,
  or a character vector of figure names (`'Index'`, `'Biomass'`,
  `'HCR'`, `'Catch'`) draws only those; see Details, Figure. Ignored
  when the MP is run by
  [`Project()`](https://msetool.openmse.com/reference/Project.md).
  Default `FALSE`.

## Value

An [advice](https://msetool.openmse.com/reference/advice-class.md)
object. When figures are drawn, `Misc$Plots` holds them as a named list
of `ggplot` objects.

## Details

### Model parameters

The leading parameters of the surplus production model are:

- `FMSY`: the fishing mortality that produces MSY. Always estimated.

- `MSY`: the maximum sustainable yield, in catch units. Always
  estimated.

- `Depletion`: biomass at the start of the first fitted year relative to
  `K`. Fixed at `Depletion` (default `1`, an unfished stock at the start
  of the fitted years), or estimated with `EstDepletion = TRUE`.

- `Shape`: the shape parameter `n` of the production function, which
  sets `BMSY/K = n^(1/(1-n))`. `n = 2` (the default) is the Schaefer
  model (`BMSY/K = 0.5`), and `n = 1` the Fox model (`BMSY/K = exp(-1)`,
  the limit as `n` approaches `1`). Fixed at `Shape`, or estimated with
  `EstShape = TRUE` with a lognormal prior (median `Shape`, CV
  `ShapeCV`, or `Priors$Shape`).

The derived quantities are `BMSY = MSY / FMSY` and
`K = BMSY / (BMSY/K)`. Lognormal priors can be set on any estimated
leading parameter with `Priors`; by default `FMSY` has a vague prior
(median `0.2`, CV `2`). With `Model = 'internal'`, the catchability of
each index is calculated at its maximum likelihood value given the
leading parameters, and the observation standard deviation of each index
is either calculated the same way (`IndexSD = 'estimate'`) or set from
the index `CV` (`IndexSD = 'data'`). See
[`FitSP()`](https://msetool.openmse.com/reference/FitSP.md) for the
model equations, and
[`SpictControl()`](https://msetool.openmse.com/reference/SpictControl.md)
for how the leading parameters map to the `spict` parameterisation with
`Model = 'spict'`, which also estimates process error and catch
observation error.

### Procedure

1.  The model is fitted to the calendar-year data (see
    [`FitSP()`](https://msetool.openmse.com/reference/FitSP.md) for the
    models and the index selection arguments, and
    [`AnnualData()`](https://msetool.openmse.com/reference/AnnualData.md)
    for seasonal data). Each fit starts from the estimates of the
    previous management cycle, if these were made with the same `Model`
    (`WarmStart` in
    [`SPControl()`](https://msetool.openmse.com/reference/SPControl.md)/[`SpictControl()`](https://msetool.openmse.com/reference/SpictControl.md)).

2.  Biomass at the start of `AdviceYear` is calculated by projecting the
    fitted model through any years between the last fitted year and
    `AdviceYear` (when there is a data lag, or `FitYears` ends before
    the last data year), with the catch set by `GapCatch`.

3.  The fishing mortality is
    `HockeyStickHCR(tunepar * FTarget * FMSY, Est = B/BMSY, Ref = 1)`,
    where `B/BMSY` is the projected status at the start of `AdviceYear`
    and the control points are
    `HCRControlPointsBiomass`/`HCRControlPointsRate` (see
    [`HockeyStickHCR()`](https://msetool.openmse.com/reference/HockeyStickHCR.md)).
    With `FractileB` (`FractileF`), the `FractileB` (`FractileF`)
    quantile of `B/BMSY` (`FMSY`) is used instead of the point estimate,
    assuming a lognormal distribution with the standard error of the
    estimate (for `B/BMSY`, the standard error at the start of the year
    after the last fitted year).

4.  The model is projected at that fishing mortality for the `Interval`
    years of the management cycle. The TAC is the mean
    (`TACYears = 'mean'`) or first-year (`'first'`) catch. With
    `AdviceType = 'Effort'`, the advice is the effort relative to the
    last historical year, `F / F(YearLH)`.

5.  The TAC is converted to `TACType` using the landed fraction of the
    removals over the last `LandedFracYears` data years (when `TACType`
    differs from `CatchType`). The change from the previous TAC (or
    effort) is scaled by `Responsiveness` and constrained by `DeltaDown`
    and `DeltaUp`, and the TAC is bounded by `TACRange` (see
    [`ConstrainTAC()`](https://msetool.openmse.com/reference/ConstrainTAC.md)).
    If the previous TAC is zero, the TAC is only bounded by `TACRange`.

If the data cannot be prepared, fewer than `MinIndexYears` years have
index observations, the model fit fails or does not converge, the
standard errors needed by `FractileB`/`FractileF` are not available, or
(with `AdviceType = 'Effort'`) the estimated fishing mortality in the
last historical year is zero, the advice is set by `OnFail`: `'hold'`
keeps the previous TAC (or effort), and `'trend'` changes it by the
ratio of the mean index over the last `FallbackYears[1]` fitted years to
the mean over the `FallbackYears[2]` years before them (the geometric
mean over indices, weighted by `IndexWeight`, and raised to
`Responsiveness`). If the data cannot be prepared, `'trend'` keeps the
previous advice. The fallback advice is constrained as in step 5. Each
such management cycle is recorded as a warning in the `Log` of the
returned [advice](https://msetool.openmse.com/reference/advice-class.md)
object.

### Diagnostics

The estimates of each management cycle are stored in the `Misc` slot of
the returned
[advice](https://msetool.openmse.com/reference/advice-class.md) object,
as the list `Advice@Misc$SurplusProduction`. Its contents are set by the
`Diagnostics` argument:

- `Model` and `par`: the model and the parameter estimates, used as
  starting values for the next fit. Always stored.

- `Summary` (`'min'` and `'full'`): a one-row `data.frame` with
  `AdviceYear`, `LastDataYear`, `Converged`, `Fallback`, the estimated
  `B_BMSY` and `F_FMSY`, `BAdvice_BMSY` (the projected status at the
  start of `AdviceYear`), `MSY`, `FMSY`, `FAdvice` (the fishing
  mortality from the harvest control rule), `Advice` (the TAC or
  relative effort before allocation), and `Message` (`'Converged'`, or
  the reason the advice was set by `OnFail`).

- `Indices` (`'min'` and `'full'`): a `data.frame` with one row per
  index used in the fit: `Index`, `Source` (`'Survey'` or `'CPUE'`),
  `Units`, `Timing`, `Weight` (the normalised `IndexWeight`), `nObs`
  (number of positive observations in the fitted years), and the
  estimated `q` and `Sigma` (`NA` when the advice is set by `OnFail`).
  The relative weight of each index in the fit is `Weight / Sigma^2`.

- `Fit` (`'full'` only): the `spfit` object returned by
  [`FitSP()`](https://msetool.openmse.com/reference/FitSP.md), including
  the estimated biomass and fishing mortality time series, the index
  catchabilities and standard deviations, the standard errors, and the
  `Log` of the fit, without the `Prep` and `Spict` elements. Not stored
  when the advice is set by `OnFail`.

In a projection, the advice objects are kept in `MSE@Misc$Advice`,
indexed by MP, management year, simulation, and stock (complex).
[`SPEstimates()`](https://msetool.openmse.com/reference/SPEstimates.md)
combines the `Summary` of every management cycle into one `data.frame`
and adds the operating model values of `B/BMSY` and `F/FMSY` (from
[`B_BMSY()`](https://msetool.openmse.com/reference/relative_ref.md) and
[`F_FMSY()`](https://msetool.openmse.com/reference/relative_ref.md)) for
the same years, to compare the estimated and true stock status.
`SPEstimates(Type = 'Indices')` combines the `Indices` of every
management cycle. The fit for a single data set can be examined directly
with [`FitSP()`](https://msetool.openmse.com/reference/FitSP.md), using
the same arguments.

Each management cycle with advice set by `OnFail` is also recorded as a
`SurplusProduction` warning in `MSE@Log`, with the reason the fit was
not used; `Log(MSE, type = 'warning')` lists these by MP, year, and
simulation. The `Converged` and `Fallback` columns of
[`SPEstimates()`](https://msetool.openmse.com/reference/SPEstimates.md)
give the same information as a `data.frame`.

### Figure

With `plot = TRUE`, the MP draws four figures of the calculation for
`Data`:

- `Index`: the observed and fitted indices;

- `Biomass`: the estimated `B/BMSY` with the projection to and from
  `AdviceYear`;

- `HCR`: the harvest control rule (`F/FMSY` against `B/BMSY`), with the
  estimated trajectory and the advice point;

- `Catch`: the observed, fitted, and projected catch with the previous,
  trial, and final TAC.

When the advice is set by `OnFail`, only the `Index` and `Catch` figures
are drawn. Set `plot` to some of the figure names to draw only those.
The figures are `ggplot` objects returned in `Misc$Plots` of the advice
object. The values used at each step, or the reason the advice was set
by `OnFail`, are printed to the console.

### Harvest control rule units

The control points `HCRControlPointsBiomass` are applied to the
estimated `B/BMSY` of the fitted model. The estimated biomass relative
to the model `K` is `B/K = B/BMSY x BMSY/K`, with the `BMSY/K` of the
fitted model (`0.5` for the Schaefer model, `exp(-1)` for the Fox model,
and estimated with `EstShape = TRUE`). A rule specified as fractions of
`SB0` is given in `B/BMSY` by dividing the control points by `BMSY/K`,
which assumes that `K` stands in for `SB0`: e.g. a threshold at
`0.3 SB0` is `0.6 B/BMSY` for the Schaefer model.

The MP records this mapping for
[`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md) (see
[`RecordSpec()`](https://msetool.openmse.com/reference/RecordMP.md) in
[`RecordMP()`](https://msetool.openmse.com/reference/RecordMP.md)): by
default as `B/K`, so the `HCR` figures of
[`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md) and of
`plot = TRUE` have a top axis in `B/K`, and the `Biomass` figures a
right axis in `B/K`. `HCRSpec` renames the units (e.g.
`RecordSpec('SB/SB0')`) and names the control points; the multiplier
stays the model `BMSY/K` unless `Mult` or `Fun` is given. The top axis
is the model's own `B/K`, not the operating model `SB/SB0`. The `HCR`
plot of
[`ReplayMP()`](https://msetool.openmse.com/reference/ReplayMP.md) marks
the operating model `B/BMSY` next to the estimate. `HCRSpec` does not
change the advice.

### Tuning

`tunepar = 1` applies the MP as specified; larger values increase the
target fishing mortality proportionally. See
[`TuneMP()`](https://msetool.openmse.com/reference/TuneMP.md).

## See also

[`FitSP()`](https://msetool.openmse.com/reference/FitSP.md),
[`SPControl()`](https://msetool.openmse.com/reference/SPControl.md),
[`SpictControl()`](https://msetool.openmse.com/reference/SpictControl.md),
[`AnnualData()`](https://msetool.openmse.com/reference/AnnualData.md),
[`SPEstimates()`](https://msetool.openmse.com/reference/SPEstimates.md),
[`Log()`](https://msetool.openmse.com/reference/Log.md),
[`B_BMSY()`](https://msetool.openmse.com/reference/relative_ref.md),
[`F_FMSY()`](https://msetool.openmse.com/reference/relative_ref.md),
[`HockeyStickHCR()`](https://msetool.openmse.com/reference/HockeyStickHCR.md),
[`ConstrainTAC()`](https://msetool.openmse.com/reference/ConstrainTAC.md),
[`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md),
[`TuneMP()`](https://msetool.openmse.com/reference/TuneMP.md)

## Examples

``` r
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [692ms]
#> ✔ Initialized hist object [606ms]
#> ✔ Calculated equilibrium unfished conditions [495ms]
#> ✔ Calculated dynamic unfished conditions [30ms]
#> ✔ Optimized catchability (q) for final depletion [61ms]
#> ✔ Calculated MSY reference points [141ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [532ms]
#> ✔ Generated historical data [45ms]
#> ✔ `Simulate()` completed [2.8s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
Adv <- SurplusProduction(Hist@Data[[1]][[1]], plot = TRUE)
#> 
#> ── SurplusProduction: TAC for 2027 = 639.7 
#> • Model fit not used: Model fit failed: Hessian not positive definite.
#> • Advice set by OnFail = "hold": previous advice kept.
#> • Previous TAC = 639.7. TAC = 639.7.


names(Adv@Misc$Plots)
#> [1] "Index" "Catch"

SP_Fox <- SetMPArgs(SurplusProduction, Shape = 1, FTarget = 0.8)

# threshold at 0.4 SB0 and limit at 0.1 SB0, assuming K stands in for SB0
SP_SB0 <- SetMPArgs(SurplusProduction, HCRControlPointsBiomass = c(0.1, 0.4) / 0.5,
                    HCRSpec = RecordSpec('SB/SB0', Names = c('LRP', 'ThRP')))
# \donttest{
MSE <- Project(Hist, MPs = list(SP_Fox = SP_Fox))
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 1 MP ────────────────
#> ✔ Prepared projections [150ms]
#> ✔ [1/1] SP_Fox [3.7s]
#> ✔ `Project()` completed [4.0s]
#> ℹ 1 assumption recorded. Use `Log(mse)` to view.
SPEstimates(MSE)
#>        MP Sim                  Stock AdviceYear LastDataYear Converged Fallback
#> 1  SP_Fox   1 Example Albacore Stock       2027         2026      TRUE    FALSE
#> 2  SP_Fox   2 Example Albacore Stock       2027         2026      TRUE    FALSE
#> 3  SP_Fox   1 Example Albacore Stock       2028         2027      TRUE    FALSE
#> 4  SP_Fox   2 Example Albacore Stock       2028         2027      TRUE    FALSE
#> 5  SP_Fox   1 Example Albacore Stock       2029         2028      TRUE    FALSE
#> 6  SP_Fox   2 Example Albacore Stock       2029         2028      TRUE    FALSE
#> 7  SP_Fox   1 Example Albacore Stock       2030         2029      TRUE    FALSE
#> 8  SP_Fox   2 Example Albacore Stock       2030         2029      TRUE    FALSE
#> 9  SP_Fox   1 Example Albacore Stock       2031         2030      TRUE    FALSE
#> 10 SP_Fox   2 Example Albacore Stock       2031         2030      TRUE    FALSE
#> 11 SP_Fox   1 Example Albacore Stock       2032         2031      TRUE    FALSE
#> 12 SP_Fox   2 Example Albacore Stock       2032         2031      TRUE    FALSE
#> 13 SP_Fox   1 Example Albacore Stock       2033         2032      TRUE    FALSE
#> 14 SP_Fox   2 Example Albacore Stock       2033         2032      TRUE    FALSE
#> 15 SP_Fox   1 Example Albacore Stock       2034         2033      TRUE    FALSE
#> 16 SP_Fox   2 Example Albacore Stock       2034         2033      TRUE    FALSE
#> 17 SP_Fox   1 Example Albacore Stock       2035         2034      TRUE    FALSE
#> 18 SP_Fox   2 Example Albacore Stock       2035         2034      TRUE    FALSE
#> 19 SP_Fox   1 Example Albacore Stock       2036         2035      TRUE    FALSE
#> 20 SP_Fox   2 Example Albacore Stock       2036         2035      TRUE    FALSE
#> 21 SP_Fox   1 Example Albacore Stock       2037         2036      TRUE    FALSE
#> 22 SP_Fox   2 Example Albacore Stock       2037         2036      TRUE    FALSE
#> 23 SP_Fox   1 Example Albacore Stock       2038         2037      TRUE    FALSE
#> 24 SP_Fox   2 Example Albacore Stock       2038         2037      TRUE    FALSE
#> 25 SP_Fox   1 Example Albacore Stock       2039         2038      TRUE    FALSE
#> 26 SP_Fox   2 Example Albacore Stock       2039         2038      TRUE    FALSE
#> 27 SP_Fox   1 Example Albacore Stock       2040         2039      TRUE    FALSE
#> 28 SP_Fox   2 Example Albacore Stock       2040         2039      TRUE    FALSE
#> 29 SP_Fox   1 Example Albacore Stock       2041         2040      TRUE    FALSE
#> 30 SP_Fox   2 Example Albacore Stock       2041         2040      TRUE    FALSE
#> 31 SP_Fox   1 Example Albacore Stock       2042         2041      TRUE    FALSE
#> 32 SP_Fox   2 Example Albacore Stock       2042         2041      TRUE    FALSE
#> 33 SP_Fox   1 Example Albacore Stock       2043         2042      TRUE    FALSE
#> 34 SP_Fox   2 Example Albacore Stock       2043         2042      TRUE    FALSE
#> 35 SP_Fox   1 Example Albacore Stock       2044         2043      TRUE    FALSE
#> 36 SP_Fox   2 Example Albacore Stock       2044         2043      TRUE    FALSE
#> 37 SP_Fox   1 Example Albacore Stock       2045         2044      TRUE    FALSE
#> 38 SP_Fox   2 Example Albacore Stock       2045         2044      TRUE    FALSE
#> 39 SP_Fox   1 Example Albacore Stock       2046         2045      TRUE    FALSE
#> 40 SP_Fox   2 Example Albacore Stock       2046         2045      TRUE    FALSE
#> 41 SP_Fox   1 Example Albacore Stock       2047         2046      TRUE    FALSE
#> 42 SP_Fox   2 Example Albacore Stock       2047         2046      TRUE    FALSE
#> 43 SP_Fox   1 Example Albacore Stock       2048         2047      TRUE    FALSE
#> 44 SP_Fox   2 Example Albacore Stock       2048         2047      TRUE    FALSE
#> 45 SP_Fox   1 Example Albacore Stock       2049         2048      TRUE    FALSE
#> 46 SP_Fox   2 Example Albacore Stock       2049         2048      TRUE    FALSE
#> 47 SP_Fox   1 Example Albacore Stock       2050         2049      TRUE    FALSE
#> 48 SP_Fox   2 Example Albacore Stock       2050         2049      TRUE    FALSE
#> 49 SP_Fox   1 Example Albacore Stock       2051         2050      TRUE    FALSE
#> 50 SP_Fox   2 Example Albacore Stock       2051         2050      TRUE    FALSE
#> 51 SP_Fox   1 Example Albacore Stock       2052         2051      TRUE    FALSE
#> 52 SP_Fox   2 Example Albacore Stock       2052         2051      TRUE    FALSE
#> 53 SP_Fox   1 Example Albacore Stock       2053         2052      TRUE    FALSE
#> 54 SP_Fox   2 Example Albacore Stock       2053         2052      TRUE    FALSE
#> 55 SP_Fox   1 Example Albacore Stock       2054         2053      TRUE    FALSE
#> 56 SP_Fox   2 Example Albacore Stock       2054         2053      TRUE    FALSE
#> 57 SP_Fox   1 Example Albacore Stock       2055         2054      TRUE    FALSE
#> 58 SP_Fox   2 Example Albacore Stock       2055         2054      TRUE    FALSE
#> 59 SP_Fox   1 Example Albacore Stock       2056         2055      TRUE    FALSE
#> 60 SP_Fox   2 Example Albacore Stock       2056         2055      TRUE    FALSE
#>       B_BMSY    F_FMSY BAdvice_BMSY       MSY      FMSY    FAdvice    Advice
#> 1  0.1873267 2.1200736    0.1873267 1951.5136 0.5430710 0.16277070  319.8271
#> 2  0.3449260 3.4462081    0.3449260  499.1150 0.1386141 0.07649861  329.2229
#> 3  0.2922592 0.7877170    0.2922592 1961.8454 0.5526473 0.25842597  423.4308
#> 4  0.4639308 1.3247134    0.4639308  568.0990 0.1747415 0.12970878  213.5111
#> 5  0.2644188 1.3152560    0.2644188 1811.6097 0.4334661 0.18338654  301.1660
#> 6  0.5502310 0.8070471    0.5502310  573.3734 0.1780402 0.14243215  270.4221
#> 7  0.2767534 0.8964468    0.2767534 1786.1950 0.4168224 0.18457124  316.2865
#> 8  0.7233797 0.6537157    0.7233797  621.0853 0.2124255 0.16994041  379.1957
#> 9  0.2974347 0.8280932    0.2974347 1769.6222 0.4064085 0.19340794  351.1960
#> 10 0.8319781 0.8204210    0.8319781  638.3801 0.2269946 0.18159572  443.0015
#> 11 0.3903315 0.6528605    0.3903315 1754.6656 0.3972906 0.24812008  526.7940
#> 12 0.8068414 1.0635161    0.8068414  614.8358 0.2072461 0.16579686  413.6030
#> 13 0.4953393 0.7848346    0.4953393 1738.2196 0.3875576 0.30715599  790.1910
#> 14 0.7773156 0.8434072    0.7773156  577.0366 0.1793266 0.14346127  373.1770
#> 15 0.5253323 0.9955266    0.5253323 1720.8563 0.3775987 0.30207900  840.1103
#> 16 0.7874041 0.8696697    0.7874041  560.0815 0.1680550 0.13444398  365.6521
#> 17 0.4502232 1.1568179    0.4502232 1705.4957 0.3690473 0.26584583  667.7881
#> 18 0.8436927 0.7891591    0.8436927  559.4691 0.1676571 0.13412567  389.1308
#> 19 0.4408919 0.9893360    0.4408919 1696.7993 0.3643094 0.25699373  639.7370
#> 20 0.8302427 1.0144269    0.8302427  546.4661 0.1593594 0.12748754  373.9554
#> 21 0.4986756 0.9434306    0.4986756 1688.2632 0.3597294 0.28702127  782.4532
#> 22 0.9319254 0.7598788    0.9319254  561.5567 0.1691110 0.13528880  428.0265
#> 23 0.5460464 1.0026147    0.5460464 1680.7446 0.3557519 0.28460149  840.3949
#> 24 0.9942274 0.8056991    0.9942274  568.4232 0.1738056 0.13904451  459.9862
#> 25 0.5938030 0.9073062    0.5938030 1674.1323 0.3522967 0.28183738  896.3812
#> 26 1.0523192 0.7319991    1.0523192  572.0859 0.1763870 0.14110957  487.7538
#> 27 0.6631837 1.0139555    0.6631837 1667.4071 0.3488230 0.27905838  977.8066
#> 28 1.0841050 0.8545934    1.0841050  576.5386 0.1796082 0.14368652  505.2060
#> 29 0.7291972 0.8382339    0.7291972 1660.9209 0.3455105 0.27640841 1053.4326
#> 30 1.1242101 0.8211579    1.1242101  582.7658 0.1842393 0.14739141  527.9849
#> 31 0.6669822 1.0591005    0.6669822 1382.9643 0.2312494 0.18499951  789.2107
#> 32 1.1732111 0.7762769    1.1732111  590.5530 0.1902336 0.15218688  556.3154
#> 33 0.7063874 0.8710767    0.7063874 1366.5545 0.2258390 0.18067121  819.5062
#> 34 1.2329268 0.7255590    1.2329268  600.4278 0.1981567 0.15852535  591.6995
#> 35 0.7484370 0.7219304    0.7484370 1346.1752 0.2192820 0.17542556  848.6957
#> 36 1.2440921 0.8456498    1.2440921  607.6385 0.2041744 0.16333954  603.6812
#> 37 0.7387320 1.1204797    0.7387320 1331.8569 0.2147786 0.17182285  829.0638
#> 38 1.2007611 1.0290284    1.2007611  612.3123 0.2081742 0.16653938  589.1908
#> 39 0.7761228 0.8600547    0.7761228 1321.5949 0.2116019 0.16928153  859.3165
#> 40 1.2311638 0.7814677    1.2311638  619.2278 0.2142137 0.17137099  609.4007
#> 41 0.8171606 0.8603269    0.8171606 1314.5197 0.2094359 0.16754871  894.8161
#> 42 1.1960819 0.9900284    1.1960819  623.6416 0.2181661 0.17453289  598.0431
#> 43 0.8489195 0.7540138    0.8489195 1300.9145 0.2053249 0.16425992  915.7964
#> 44 1.1943790 0.9016055    1.1943790  629.8543 0.2238315 0.17906516  598.0431
#> 45 0.8726587 1.0193400    0.8726587 1300.9558 0.2053373 0.16426983  938.8651
#> 46 1.2064072 0.8153041    1.2064072  633.4155 0.2271384 0.18171075  612.1425
#> 47 0.9191119 0.8361611    0.9191119 1299.2985 0.2048412 0.16387300  982.4568
#> 48 1.2406075 0.7447775    1.2406075  639.2599 0.2326659 0.18613271  633.3634
#> 49 0.9573164 0.8849390    0.9573164 1300.3519 0.2051564 0.16412514 1020.0507
#> 50 1.2243884 0.8650378    1.2243884  641.1041 0.2344375 0.18754996  633.3634
#> 51 0.9976563 0.8335178    0.9976563 1300.8941 0.2053188 0.16425507 1059.1678
#> 52 1.1956715 0.9116945    1.1956715  641.4461 0.2347673 0.18781388  615.0260
#> 53 1.0218298 0.7966131    1.0218298 1294.6008 0.2034405 0.16275240 1076.8693
#> 54 1.2129901 0.7843951    1.2129901  644.1013 0.2373404 0.18987234  625.5178
#> 55 1.0257392 0.9115562    1.0257392 1290.7597 0.2023012 0.16184097 1076.8693
#> 56 1.2127183 0.8421560    1.2127183  647.2590 0.2404339 0.19234712  625.5178
#> 57 1.0735308 0.7161782    1.0735308 1289.5011 0.2019291 0.16154327 1121.3745
#> 58 1.1998682 0.8815405    1.1998682  649.7020 0.2428491 0.19427926  625.5178
#> 59 1.0910169 0.8595056    1.0910169 1291.0633 0.2023911 0.16191288 1139.2618
#> 60 1.2055110 0.8172793    1.2055110  651.5768 0.2447141 0.19577126  625.5178
#>      Message OM_B_BMSY OM_F_FMSY
#> 1  Converged 0.2084090 2.5024377
#> 2  Converged 0.6442688 0.8948246
#> 3  Converged 0.2322202 1.3076205
#> 4  Converged 0.6945780 0.4738285
#> 5  Converged 0.2478489 1.6346405
#> 6  Converged 0.7511697 0.2672355
#> 7  Converged 0.2899042 1.0278303
#> 8  Converged 0.8168622 0.3107759
#> 9  Converged 0.3457022 0.8797770
#> 10 Converged 0.8875846 0.4160951
#> 11 Converged 0.4180248 0.8191606
#> 12 Converged 0.9538390 0.4568618
#> 13 Converged 0.4745164 1.0602183
#> 14 Converged 1.0212570 0.3857551
#> 15 Converged 0.4929198 1.4141493
#> 16 Converged 1.0919825 0.3205258
#> 17 Converged 0.5106810 1.4374462
#> 18 Converged 1.1806414 0.2922314
#> 19 Converged 0.5727138 1.0741866
#> 20 Converged 1.2998109 0.2909954
#> 21 Converged 0.6399219 0.8989543
#> 22 Converged 1.4436758 0.2588111
#> 23 Converged 0.6710262 0.9549638
#> 24 Converged 1.5921234 0.2651366
#> 25 Converged 0.6756753 0.9384088
#> 26 Converged 1.7334162 0.2548840
#> 27 Converged 0.6729086 0.9927099
#> 28 Converged 1.8458585 0.2456524
#> 29 Converged 0.6611495 1.1199638
#> 30 Converged 1.9184953 0.2340820
#> 31 Converged 0.6418231 1.2709002
#> 32 Converged 1.9563218 0.2321551
#> 33 Converged 0.6630187 0.9405646
#> 34 Converged 1.9723317 0.2397577
#> 35 Converged 0.6954631 0.9440034
#> 36 Converged 1.9865551 0.2547233
#> 37 Converged 0.7435437 0.9462814
#> 38 Converged 2.0062439 0.2612231
#> 39 Converged 0.7871577 0.8756634
#> 40 Converged 2.0228210 0.2543276
#> 41 Converged 0.8240965 0.8101741
#> 42 Converged 2.0335682 0.2594303
#> 43 Converged 0.8543770 0.7986050
#> 44 Converged 2.0378029 0.2528419
#> 45 Converged 0.8747828 0.8015267
#> 46 Converged 2.0211778 0.2521217
#> 47 Converged 0.9217619 0.7769192
#> 48 Converged 1.9914369 0.2574933
#> 49 Converged 0.9895837 0.8076496
#> 50 Converged 1.9666351 0.2710777
#> 51 Converged 1.0520610 0.7976726
#> 52 Converged 1.9434891 0.2782083
#> 53 Converged 1.1254063 0.7361492
#> 54 Converged 1.9201929 0.2731559
#> 55 Converged 1.1859629 0.7103772
#> 56 Converged 1.8873333 0.2799997
#> 57 Converged 1.2208592 0.6620845
#> 58 Converged 1.8515096 0.2848734
#> 59 Converged 1.2299742 0.6363344
#> 60 Converged 1.8495416 0.2900850
# }
```
