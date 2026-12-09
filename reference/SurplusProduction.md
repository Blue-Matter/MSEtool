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
# \donttest{
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [674ms]
#> ✔ Initialized hist object [526ms]
#> ✔ Calculated equilibrium unfished conditions [459ms]
#> ✔ Calculated dynamic unfished conditions [29ms]
#> ✔ Optimized catchability (q) for final depletion [51ms]
#> ✔ Calculated MSY reference points [93ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [492ms]
#> ✔ Generated historical data [48ms]
#> ✔ `Simulate()` completed [2.7s]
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
MSE <- Project(Hist, MPs = list(SP_Fox = SP_Fox))
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 1 MP ────────────────
#> ✔ Prepared projections [94ms]
#> ✔ [1/1] SP_Fox [2.9s]
#> ✔ `Project()` completed [3.1s]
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
#> 1  0.1885243 2.1091610    0.1885243 1954.4044 0.5457260 0.16461215  319.8271
#> 2  0.3449260 3.4462081    0.3449260  499.1150 0.1386141 0.07649861  329.2229
#> 3  0.2935744 0.7845225    0.2935744 1963.7364 0.5544264 0.26042469  427.4653
#> 4  0.4639308 1.3247134    0.4639308  568.0990 0.1747415 0.12970878  213.5111
#> 5  0.2619706 1.3367834    0.2619706 1807.0747 0.4304338 0.18041761  294.9488
#> 6  0.5502310 0.8070471    0.5502310  573.3734 0.1780402 0.14243215  270.4221
#> 7  0.2738006 0.8905878    0.2738006 1779.7979 0.4127628 0.18082355  308.4076
#> 8  0.7233797 0.6537157    0.7233797  621.0853 0.2124255 0.16994041  379.1957
#> 9  0.2982924 0.8082239    0.2982924 1759.0426 0.3999321 0.19087472  349.0320
#> 10 0.8319781 0.8204210    0.8319781  638.3801 0.2269946 0.18159572  443.0015
#> 11 0.3901914 0.6503011    0.3901914 1737.9759 0.3874156 0.24186600  523.5479
#> 12 0.8068414 1.0635161    0.8068414  614.8358 0.2072461 0.16579686  413.6030
#> 13 0.4954717 0.7831150    0.4954717 1720.6820 0.3775003 0.29926517  785.3219
#> 14 0.7773156 0.8434072    0.7773156  577.0366 0.1793266 0.14346127  373.1770
#> 15 0.5203250 1.0092503    0.5203250 1688.5267 0.3598696 0.28789568  812.4520
#> 16 0.7874041 0.8696697    0.7874041  560.0815 0.1680550 0.13444398  365.6521
#> 17 0.4584880 1.1267236    0.4584880 1643.6896 0.3368864 0.24713337  653.7730
#> 18 0.8436927 0.7891591    0.8436927  559.4691 0.1676571 0.13412567  389.1308
#> 19 0.4526784 0.9898581    0.4526784 1550.3961 0.2942077 0.21309037  590.9648
#> 20 0.8302427 1.0144269    0.8302427  546.4661 0.1593594 0.12748754  373.9554
#> 21 0.4555073 1.0872488    0.4555073 1384.1456 0.2316428 0.16882400  517.3296
#> 22 0.9319254 0.7598788    0.9319254  561.5567 0.1691110 0.13528880  428.0265
#> 23 0.5515790 0.7824681    0.5515790 1378.1240 0.2296409 0.18371273  664.0356
#> 24 0.9942274 0.8056991    0.9942274  568.4232 0.1738056 0.13904451  459.9862
#> 25 0.6360447 0.7844521    0.6360447 1368.7143 0.2265446 0.18123568  747.7716
#> 26 1.0523192 0.7319991    1.0523192  572.0859 0.1763870 0.14110957  487.7538
#> 27 0.7385258 0.8908940    0.7385258 1381.8356 0.2308733 0.18469868  863.1703
#> 28 1.0841050 0.8545934    1.0841050  576.5386 0.1796082 0.14368652  505.2060
#> 29 0.8331539 0.7468946    0.8331539 1383.1073 0.2312970 0.18503759  961.7336
#> 30 1.1242101 0.8211579    1.1242101  582.7658 0.1842393 0.14739141  527.9849
#> 31 0.9231570 0.7013164    0.9231570 1383.3940 0.2313926 0.18511407 1053.7737
#> 32 1.1732111 0.7762769    1.1732111  590.5530 0.1902336 0.15218688  556.3154
#> 33 0.9498353 0.8350021    0.9498353 1370.9077 0.2272624 0.18180996 1070.5427
#> 34 1.2329268 0.7255590    1.2329268  600.4278 0.1981567 0.15852535  591.6995
#> 35 0.9823849 0.6955206    0.9823849 1350.7448 0.2207363 0.17658902 1086.2416
#> 36 1.2440920 0.8456498    1.2440920  607.6385 0.2041744 0.16333954  603.6812
#> 37 0.9326025 1.1057289    0.9326025 1333.2237 0.2152038 0.17216302 1022.7474
#> 38 1.2007611 1.0290284    1.2007611  612.3123 0.2081742 0.16653938  589.1908
#> 39 0.9353503 0.8638465    0.9353503 1317.2691 0.2102740 0.16821923 1022.7474
#> 40 1.2311638 0.7814677    1.2311638  619.2278 0.2142137 0.17137099  609.4007
#> 41 0.9372170 0.8832313    0.9372170 1304.1188 0.2062857 0.16502852 1003.7678
#> 42 1.1960819 0.9900284    1.1960819  623.6416 0.2181661 0.17453289  598.0431
#> 43 0.9373363 0.7656231    0.9373363 1284.4787 0.2004509 0.16036070  988.0613
#> 44 1.1943790 0.9016055    1.1943790  629.8543 0.2238315 0.17906516  598.0431
#> 45 0.9302444 1.0384679    0.9302444 1280.2269 0.1992064 0.15936514  977.9049
#> 46 1.2064072 0.8153041    1.2064072  633.4155 0.2271384 0.18171075  612.1425
#> 47 0.9539420 0.8494594    0.9539420 1275.1732 0.1977357 0.15818856  996.2793
#> 48 1.2406075 0.7447775    1.2406075  639.2599 0.2326659 0.18613271  633.3634
#> 49 0.9761433 0.8950363    0.9761433 1273.5872 0.1972760 0.15782082 1015.9189
#> 50 1.2243884 0.8650378    1.2243884  641.1041 0.2344375 0.18754996  633.3634
#> 51 1.0051736 0.8405024    1.0051736 1272.1652 0.1968646 0.15749167 1042.0186
#> 52 1.1956715 0.9116945    1.1956715  641.4461 0.2347673 0.18781388  615.0260
#> 53 1.0192477 0.8028872    1.0192477 1265.1952 0.1948581 0.15588647 1042.0186
#> 54 1.2129901 0.7843951    1.2129901  644.1013 0.2373404 0.18987234  625.5178
#> 55 1.0197739 0.9086790    1.0197739 1261.0216 0.1936646 0.15493172 1042.0186
#> 56 1.2127183 0.8421560    1.2127183  647.2590 0.2404339 0.19234712  625.5178
#> 57 1.0649354 0.7150860    1.0649354 1259.5759 0.1932526 0.15460211 1086.8336
#> 58 1.1998682 0.8815405    1.1998682  649.7020 0.2428491 0.19427926  625.5178
#> 59 1.0838294 0.8590338    1.0838294 1260.8765 0.1936233 0.15489865 1105.4719
#> 60 1.2055110 0.8172793    1.2055110  651.5768 0.2447141 0.19577126  625.5178
#>      Message OM_B_BMSY OM_F_FMSY
#> 1  Converged 0.2084090 2.5024377
#> 2  Converged 0.6442688 0.8948246
#> 3  Converged 0.2322202 1.3076205
#> 4  Converged 0.6945780 0.4738285
#> 5  Converged 0.2471095 1.6537110
#> 6  Converged 0.7511697 0.2672355
#> 7  Converged 0.2900762 1.0078119
#> 8  Converged 0.8168622 0.3107759
#> 9  Converged 0.3472715 0.8542811
#> 10 Converged 0.8875846 0.4160951
#> 11 Converged 0.4203498 0.8089051
#> 12 Converged 0.9538390 0.4568618
#> 13 Converged 0.4779905 1.0457954
#> 14 Converged 1.0212570 0.3857551
#> 15 Converged 0.4979801 1.3908371
#> 16 Converged 1.0919825 0.3205258
#> 17 Converged 0.5214894 1.3630642
#> 18 Converged 1.1806414 0.2922314
#> 19 Converged 0.5877917 1.0205429
#> 20 Converged 1.2998109 0.2909954
#> 21 Converged 0.6653426 0.7971758
#> 22 Converged 1.4436758 0.2588111
#> 23 Converged 0.7423872 0.5780786
#> 24 Converged 1.5921234 0.2651366
#> 25 Converged 0.7774697 0.6382460
#> 26 Converged 1.7334162 0.2548840
#> 27 Converged 0.7992394 0.6819685
#> 28 Converged 1.8458585 0.2456524
#> 29 Converged 0.8055641 0.7823967
#> 30 Converged 1.9184953 0.2340820
#> 31 Converged 0.8016374 0.8870842
#> 32 Converged 1.9563218 0.2321551
#> 33 Converged 0.7831086 0.9852731
#> 34 Converged 1.9723317 0.2397577
#> 35 Converged 0.7803578 1.0419406
#> 36 Converged 1.9865551 0.2547233
#> 37 Converged 0.7963648 1.0894966
#> 38 Converged 2.0062439 0.2612231
#> 39 Converged 0.8134511 1.0233634
#> 40 Converged 2.0228210 0.2543276
#> 41 Converged 0.8262181 0.9492391
#> 42 Converged 2.0335682 0.2594303
#> 43 Converged 0.8398420 0.9070657
#> 44 Converged 2.0378029 0.2528419
#> 45 Converged 0.8493061 0.8924916
#> 46 Converged 2.0211778 0.2521217
#> 47 Converged 0.8900743 0.8434636
#> 48 Converged 1.9914369 0.2574933
#> 49 Converged 0.9554097 0.8576772
#> 50 Converged 1.9666351 0.2710777
#> 51 Converged 1.0182743 0.8304022
#> 52 Converged 1.9434891 0.2782083
#> 53 Converged 1.0939820 0.7523099
#> 54 Converged 1.9201929 0.2731559
#> 55 Converged 1.1600597 0.7093183
#> 56 Converged 1.8873333 0.2799997
#> 57 Converged 1.2009337 0.6558553
#> 58 Converged 1.8515096 0.2848734
#> 59 Converged 1.2162806 0.6269450
#> 60 Converged 1.8495416 0.2900850
# }
```
