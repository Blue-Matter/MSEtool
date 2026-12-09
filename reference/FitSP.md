# Fit a Surplus Production Model to Catch and Index Data

Fits a Pella-Tomlinson surplus production model to the catch and one or
more relative abundance indices in a
[data](https://msetool.openmse.com/reference/data-class.md) object, and
returns estimates of stock status and MSY-based reference points. The
fitted model is used by the
[`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md)
management procedure, and `FitSP()` can also be used directly on real or
simulated `Data` objects.

## Usage

``` r
FitSP(
  Data,
  Indices = NULL,
  IndexSource = "auto",
  IndexFreq = NULL,
  IndexWeight = NULL,
  IndexSeasons = NULL,
  IndexUnits = c("Biomass", "Number"),
  CatchType = c("Removals", "Landings"),
  FitYears = NULL,
  Model = c("internal", "spict"),
  Shape = 2,
  EstShape = FALSE,
  ShapeCV = 0.5,
  Depletion = 1,
  EstDepletion = FALSE,
  IndexSD = c("estimate", "data"),
  Priors = list(FMSY = c(0.2, 2)),
  Control = NULL,
  Start = NULL,
  Uncertainty = FALSE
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

- Model:

  Character. The surplus production model: `'internal'` (default) or
  `'spict'`; see Models.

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

  Character. `'estimate'` (default) or `'data'`; see Model.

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

- Start:

  `NULL` (default), or a named list or vector with starting values for
  the estimated parameters (`FMSY`, `MSY`, `Depletion`, `Shape`), e.g.
  the `par` of a previous fit. Used only if it includes both `FMSY` and
  `MSY`; otherwise the fit starts from a grid search (see
  [`SPControl()`](https://msetool.openmse.com/reference/SPControl.md)).

- Uncertainty:

  Logical. Calculate the standard errors in `SE`? Default `FALSE`.
  Overridden by `Hessian` in
  [`SPControl()`](https://msetool.openmse.com/reference/SPControl.md) or
  `SDReport` in
  [`SpictControl()`](https://msetool.openmse.com/reference/SpictControl.md)
  when these are not `'auto'`.

## Value

An object of class `spfit`, a list with elements:

- `Model`, `Converged` (logical), `Message`

- `par`: named vector of `FMSY`, `MSY`, `Depletion`, `Shape`

- `Est`: names of the estimated parameters

- `Years`: fitted years

- `B` and `B_BMSY` (length `length(Years) + 1`: at the start of each
  fitted year and after the last), and `F`, `F_FMSY`, and `CatchPred`
  (one per fitted year; `CatchPred` is `NA` for `Model = 'spict'`)

- `BMSY`, `FMSY`, `MSY`, `K`, `Shape`, `Depletion`

- `q`, `Sigma`: catchability and observation standard deviation of each
  index

- `IndexPred`: fitted value of each index (`[nYear x nIndex]`): the
  catchability times the biomass at the index timing

- `Indices`: a `data.frame` with one row per index used in the fit:
  `Index` (name), `Source` (`'Survey'` or `'CPUE'`), `Units`, `Timing`,
  `Weight` (the `IndexWeight` multiplier of its negative log-likelihood,
  normalised to a mean of `1`), `nObs` (number of positive observations
  in the fitted years), `q`, and `Sigma`

- `Terminal`: named vector of `B_BMSY` (after the last fitted year) and
  `F_FMSY` (in the last fitted year)

- `SE`: named vector of standard errors of `logB_BMSY` (as in
  `Terminal`), `logFMSY`, `logF_FMSY` (as in `Terminal`), and `logMSY`
  (`NA` unless calculated)

- `NLL` (objective function value), `Time` (seconds), `Log` (character
  vector of assumptions and warnings)

- `Control`, `Prep` (the prepared data), and, for `Model = 'spict'`,
  `Spict` (the `spict` fit)

If the model cannot be fitted, `Converged` is `FALSE`, `Message` gives
the reason, and the estimates are `NA` or absent.

## Details

### Model

Biomass follows \$\$\frac{dB}{dt} = \gamma \\ MSY \left\[\frac{B}{K} -
\left(\frac{B}{K}\right)^n\right\] - F B, \qquad \gamma =
\frac{n^{n/(n-1)}}{n-1},\$\$ where `n` is the shape parameter (`Shape`;
`2` is the Schaefer model, and `n = 1` the Fox model, used when `Shape`
is within `FoxTol` of `1`; see
[`SPControl()`](https://msetool.openmse.com/reference/SPControl.md)).
The estimated parameters are `FMSY` and `MSY`, and optionally the
initial depletion (`B/K` at the start of the first fitted year,
`Depletion`) and `Shape`. Carrying capacity is
`K = MSY / (FMSY * BMSY/K)` with `BMSY/K = n^(1/(1-n))`.

The model is deterministic (no process error) and the catch is assumed
known. The fishing mortality in each year is solved so that the
predicted catch equals the observed catch. Each year is integrated in
`nSubStep` sub-steps (see
[`SPControl()`](https://msetool.openmse.com/reference/SPControl.md)).

Each index is assumed proportional to biomass at the index's `Timing`
within the year, with lognormal observation error. The catchability of
each index is calculated analytically at its maximum likelihood value.
The observation standard deviation is either estimated for each index
(`IndexSD = 'estimate'`, with lower bound `MinSD`, see
[`SPControl()`](https://msetool.openmse.com/reference/SPControl.md)) or
calculated from the index `CV` in `Data` (`IndexSD = 'data'`,
`sd = sqrt(log(1 + CV^2))`). The negative log-likelihood of each index
is multiplied by its `IndexWeight`.

For seasonal data (`Data@Seasons > 1`), `Data` is first aggregated to
calendar years with
[`AnnualData()`](https://msetool.openmse.com/reference/AnnualData.md).
The timing of an aggregated index is the mean timing, as a fraction of
the calendar year, of the seasons in `IndexSeasons`.

### Models

- `Model = 'internal'` (default): the model above, fitted by maximum
  likelihood with
  [`stats::nlminb()`](https://rdrr.io/r/stats/nlminb.html), using the
  exact gradient and Hessian of the negative log-likelihood. Numerical
  settings are set with
  [`SPControl()`](https://msetool.openmse.com/reference/SPControl.md).

- `Model = 'spict'`: the stochastic surplus production model in
  continuous time (SPiCT; Pedersen and Berg 2017), fitted with the
  `spict` package, which must be installed (see
  [`SpictControl()`](https://msetool.openmse.com/reference/SpictControl.md)).
  SPiCT estimates process error and observation error in the catch as
  well as the indices. The `FitSP()` arguments are converted to `spict`
  inputs as described in
  [`SpictControl()`](https://msetool.openmse.com/reference/SpictControl.md).

## References

Pedersen, M. W. and Berg, C. W. 2017. A stochastic surplus production
model in continuous time. Fish and Fisheries 18: 226-243.

## See also

[`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md),
[`SPControl()`](https://msetool.openmse.com/reference/SPControl.md),
[`SpictControl()`](https://msetool.openmse.com/reference/SpictControl.md),
[`AnnualData()`](https://msetool.openmse.com/reference/AnnualData.md)

## Examples

``` r
# \donttest{
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [705ms]
#> ✔ Initialized hist object [492ms]
#> ✔ Calculated equilibrium unfished conditions [490ms]
#> ✔ Calculated dynamic unfished conditions [30ms]
#> ✔ Optimized catchability (q) for final depletion [57ms]
#> ✔ Calculated MSY reference points [113ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [470ms]
#> ✔ Generated historical data [41ms]
#> ✔ `Simulate()` completed [2.6s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
Fit  <- FitSP(Hist@Data[[1]][[1]])
Fit$Terminal
#>      B_BMSY      F_FMSY 
#> 0.008582374 9.818940855 
# }
```
