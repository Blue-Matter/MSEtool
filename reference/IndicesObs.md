# IndicesObs Constructor and Accessors

Construct an
[indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
object defining observation error for a CPUE or survey abundance index,
or access and replace individual slots.

## Usage

``` r
IndicesObs(
  CV = NULL,
  Error = NULL,
  Areas = NULL,
  Units = NULL,
  Selectivity = NULL,
  TruncSD = 3,
  Ref = NULL,
  Beta = NULL,
  AC = NULL,
  qInc = NULL,
  MaxGap = NULL,
  DataCV = NULL,
  Misc = list()
)

Areas(x)

Areas(x) <- value

Beta(x)

Beta(x) <- value

Stats(x)

Stats(x) <- value

Type(x)

Type(x) <- value
```

## Arguments

- CV:

  `numeric` or `NULL`. Coefficient of variation of the lognormal index
  observation error. Accepted forms:

  - `NULL` (default): no observation error is generated unless `Error`
    is supplied directly.

  - Length-1 scalar: a single CV applied uniformly across all
    simulations and years when generating the `Error` array internally.

  - Length-2 vector `c(mean, sd)`: `CV` is itself drawn stochastically —
    a unique CV per simulation is generated before being used to
    generate the `Error` array.

  - Length-`nSim` named array: used directly, one CV per simulation.

  When conditioning on real data, a `CV` supplied here sets the
  observation error for projection years; otherwise `CV` is set from the
  simulation-specific standard deviation of historical log-residuals
  estimated by
  [`CalcResidualStats()`](https://msetool.openmse.com/reference/CalcResidualStats.md).
  Ignored if `Error` is supplied directly.

- Error:

  `numeric` array or `NULL`. Pre-specified lognormal observation error
  multipliers with dimensions `nSim x nYear` and named dimnames (`Sim`,
  `Year`). When supplied, `Error` is used directly and `CV` is ignored
  for error generation. When real index data are provided in `OM@Data`,
  the projection years of a supplied `Error` are used and the historical
  years are replaced by the conditioned residuals. Default `NULL`, in
  which case `Error` is generated from `CV` internally.

- Areas:

  `integer` vector or `NULL`. Indices of the spatial areas that
  contribute to this index (e.g., `c(1, 2)` for a two-area model where
  the index covers only the first two areas). Default `NULL`, in which
  case all areas are used.

- Units:

  `character(1)` or `NULL`. Units determining how the simulated
  population is converted to an index value. Must be one of:

  - `"Biomass"` (default): sum of numbers-at-age multiplied by
    weight-at-age over the selected ages and areas.

  - `"Number"`: sum of numbers-at-age over the selected ages and areas.

  - `"Recruitment"`: abundance of the youngest age class, summed over
    areas. For seasonal models, the first non-zero age class in each
    simulation and year is used. Default `NULL` (treated as
    `"Biomass"`).

- Selectivity:

  Selectivity-at-age of this index, multiplied by numbers-at-age before
  they are summed into the index. Accepted forms:

  - `NULL` (default): selectivity of the fleet in `OM@Fleet` with the
    same name as the index. Indices that are not fleets must set
    `Selectivity`.

  - `"Biomass"`: flat selectivity of 1 for all age classes.

  - `"SBiomass"`: maturity-at-age.

  - Numeric vector named by age, e.g. `c('3' = 1, '4' = 1, '5' = 1)`.
    Ages not named have selectivity 0. An unnamed vector must have one
    value per age class.

  - Array with named dimnames including `Age` and optionally `Sim`,
    `Year`, and `Area`, for selectivity that varies by simulation, year,
    or area. `Age` must cover the stock's age classes.

  - List of any of the numeric forms, named by stock (or in stock
    order), for indices of multi-stock complexes.

  [`AddIndex()`](https://msetool.openmse.com/reference/AddIndex.md) adds
  an index and its selectivity to an operating model in one step;
  [`AddAgeIndices()`](https://msetool.openmse.com/reference/AddIndex.md)
  adds an age-disaggregated index as one index per age class.

- TruncSD:

  `numeric(1)`. Number of standard deviations at which the log-scale
  innovations of generated observation errors are truncated, so no
  single year draws an extreme error. Applies to errors generated from
  `CV` in all years, and to projection errors generated when the index
  is conditioned on real data. The errors keep the log-scale standard
  deviation given by `CV`, the autocorrelation `AC` and a mean of 1.
  With `AC` non-zero, an error can exceed `TruncSD` standard deviations.
  Default `3`; `Inf` is no truncation. See
  [`GenResiduals()`](https://msetool.openmse.com/reference/GenResiduals.md).

- Ref:

  `numeric` or `NULL`. Reference index value, reported in the `Ref` slot
  of simulated index data. The reference value is the index value
  expected when the total biomass of the stocks in the complex is at
  `BMSY` (or, when `BMSY` is not available, in the historical year
  closest to half of unfished biomass), on the scale of the simulated
  index (`Efficiency * NomIndex^Beta`), multiplied by a per-simulation
  value. Accepted forms:

  - `NULL` (default): no reference value.

  - Non-negative scalar: interpreted as the CV of a lognormal
    distribution; a unique multiplier is drawn per simulation as
    `rlnorm(nSim, mconv(1, Ref), sdconv(1, Ref))` internally. `0` gives
    a multiplier of 1.

  - Length-`nSim` vector or named array: multipliers used directly.

- Beta:

  `numeric` or `NULL`. Hyperstability/hyperdepletion parameter:
  `Observed_t = Efficiency * NomIndex_t^Beta * Error_t` (Harley et al.
  2001). `Beta < 1` is hyperstable, `Beta > 1` hyperdeplete. Must be
  positive. Default `NULL` (`Beta = 1`, proportional). A supplied value
  is used as-is for historical/projected data generation; only
  `Efficiency` is then fit when conditioning on real data. If `NULL` and
  `SimControl(EstimateBeta = TRUE)`, `Beta` is instead estimated per
  simulation by log-linear regression when conditioned – otherwise it
  stays at `1`.

- AC:

  `numeric`, `array`, or `NULL`. Lag-1 autocorrelation of index
  residuals, one value per simulation. Values must be within (-1, 1),
  exclusive. A scalar applies to all simulations, a length-2 vector
  `c(lower, upper)` gives one value per simulation drawn from a uniform
  distribution, and a length-`nSim` vector is used directly. Default
  `NULL` (`AC = 0`, independent errors). When `Error` is generated from
  `CV`, the log errors follow a stationary AR(1) process with this
  autocorrelation, with mean error 1 and log-scale standard deviation
  `sdconv(1, CV)`. When conditioning on real data, an `AC` supplied here
  is used for projection years; otherwise `AC` is estimated from the
  historical residuals.

- qInc:

  `numeric` or `NULL`. Annual percentage change in index catchability
  during projection years (e.g. `2` = 2% per year; negative values
  indicate declining catchability). Default `NULL` (no change). Accepted
  forms:

  - Scalar: applied to all simulations.

  - Length-2 vector `c(lower, upper)`: one value per simulation drawn
    from a uniform distribution.

  - Length-`nSim` vector: used directly.

  See "Projected Change in Catchability" below. Also get or set with
  [`qInc()`](https://msetool.openmse.com/reference/Catchability.md) and
  `qInc<-`.

- MaxGap:

  `numeric(1)` or `NULL`. Largest number of calendar years between the
  last historical observation of the index and the last historical year
  for which the index is generated in projection years. `NULL` (default)
  is `5`; `0` generates the index only when it is observed in the last
  historical year; `Inf` or `NA` always generates it. An index with no
  historical observations is not generated. Index values supplied for
  projection years in `OM@Data` are always used. Also get or set with
  [`MaxGap()`](https://msetool.openmse.com/reference/Obs-accessors.md)
  and `MaxGap<-`.

- DataCV:

  `numeric` or `NULL`. Coefficient of variation reported in the `CV`
  slot of the generated index data, which MPs can use. A scalar, or
  values named by year that apply from that year onwards (e.g.
  `c('1990' = 0.4, '2010' = 0.2)`). Real data CVs take precedence in
  historical years, and CVs supplied for projection years in `OM@Data`
  take precedence in projection years. `NULL` (default): in projection
  years, a series with real historical data reports the
  observation-error CV of each simulation (`CV`, conditioned on the real
  data unless supplied), and a simulated series reports
  `SimControl(DataCV)`. Also get or set with
  [`DataCV()`](https://msetool.openmse.com/reference/Obs-accessors.md)
  and `DataCV<-`.

- Misc:

  `list`. Miscellaneous additional objects. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- x:

  An
  [indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
  object, for the accessor and replacement functions.

- value:

  The value to assign to the slot.

## Value

- `IndicesObs()` returns an
  [indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
  object.

- `Areas()`, `Beta()`, `Stats()`, and `Type()` return the corresponding
  slot of an
  [indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
  object `x`.

- Their replacement forms return `x` with the slot replaced.

The settings shared with other observation components (`CV`, `Error`,
`AC`, `DataCV`, `MaxGap`) are documented in
[Obs-accessors](https://msetool.openmse.com/reference/Obs-accessors.md);
`Efficiency` and `qInc` in
[`Catchability()`](https://msetool.openmse.com/reference/Catchability.md);
`Selectivity` in
[`IndexSelectivity()`](https://msetool.openmse.com/reference/IndexSelectivity.md);
and `TruncSD` and `Units` in
[Model-accessors](https://msetool.openmse.com/reference/Model-accessors.md).
[`CPUE()`](https://msetool.openmse.com/reference/Data-accessors.md) and
[`Survey()`](https://msetool.openmse.com/reference/Data-accessors.md),
which access the
[indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
slots of an [obs](https://msetool.openmse.com/reference/obs-class.md)
object, are documented in
[Data-accessors](https://msetool.openmse.com/reference/Data-accessors.md).

## Details

### Projected Change in Catchability

In projection years, simulated index values are
`Efficiency * NomIndex_t^Beta * Error_t * (1 + qInc / 100)^(t - t_H)`,
where `t - t_H` is the time in years since the last historical time step
(a fraction of a year for each season of a seasonal model). The
multiplier is 1 in the historical period, so `qInc` has no effect on
historical data, conditioning on real data, or `Ref`. Index values
supplied for projection years in `OM@Data` are used as-is.

### Observation Error Generation

The `Error` array (`nSim x nYear`) is obtained in one of three ways, in
order of precedence:

1.  **User-supplied `Error`**: stored directly; `CV` is not used.

2.  **Stochastic from `CV`**: if `Error` is `NULL` and `CV` is
    specified, Internally the model generates a lognormal array where
    each cell is `rlnorm(1, mconv(1, CV[sim]), sdconv(1, CV[sim]))`.
    `CV` is first expanded to length `nSim` internally — a length-2
    input triggers a stochastic draw of a unique CV per simulation.

3.  **Conditioned from real data**:
    [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)
    sets the historical years of `Error` from the residuals between the
    observed and simulated index, and generates projection years from
    `CV` and `AC` (see "Conditioning on Real Data").

`Ref` is expanded internally: a scalar is treated as the CV of a
lognormal from which one reference value multiplier per simulation is
drawn; a length-`nSim` input is used directly.

### Conditioning on Real Data

When real index data are provided (via `OM@Data`),
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)
conditions the observation model and the following slots are estimated:

- `Efficiency` (`q`) is always fit per simulation by log-linear
  regression of `log(Observed)` on `log(NomIndex)`, under
  `Observed_t = Efficiency * NomIndex_t^Beta * Error_t`, and multiplied
  by the mean of the exponentiated log-residuals (smearing correction),
  so the historical `Error` has mean 1, as the projection `Error` does.
  `Beta` is jointly estimated the same way, but only when
  `SimControl(EstimateBeta = TRUE)` and the user has not already
  supplied a value for that index; otherwise `Beta` is held fixed (at
  the user's value, or `1`). When estimated, each simulation gets an
  explicit fit `Status` (`"estimated"`, `"fixed_low_variance"`,
  `"fixed_not_significant"`, `"fixed_bounds"`, ...) plus `SE_Beta`, a
  confidence interval, `R2`, and `PValue`, stored in `Misc$BetaFit` (see
  [`EstimateBeta()`](https://msetool.openmse.com/reference/EstimateBeta.md))
  and summarized by
  [`IndexFitTable()`](https://msetool.openmse.com/reference/IndexFitTable.md).

- `Stats`: a data frame computed by
  [`CalcResidualStats()`](https://msetool.openmse.com/reference/CalcResidualStats.md)
  with columns `Sim`, `AC` (lag-1 autocorrelation of log-residuals),
  `SD` (standard deviation of log-residuals), and `NA_Season` (a
  list-column indicating which seasons, if any, have no observations in
  any year).

- `AC` and `CV`: values supplied by the user before conditioning are
  kept and used for projection years. Otherwise they are set from
  `Stats$AC` (`0` where it cannot be estimated) and `Stats$SD` (the
  latter converted from log-scale SD to CV via the inverse of
  [`sdconv()`](https://msetool.openmse.com/reference/sdconv.md)).

- `Error`: the historical years are the residuals, with mean 1, so
  historical data match the observed index. The projection years are
  taken from a user-supplied `Error`, or else generated by
  [`GenResiduals()`](https://msetool.openmse.com/reference/GenResiduals.md)
  from `CV`, `AC` and `TruncSD`, starting from the last historical
  residual.

`Stats` always holds the estimated residual statistics. Values are
recorded as user-supplied in `Misc$UserSupplied` when the object is
populated.

### Selectivity Notes

Index selectivity is set only on the
[indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
object, and is used both when conditioning on real index data and when
generating simulated index data. CPUE indices named after a fleet use
that fleet's selectivity when `Selectivity` is `NULL`. Survey indices
must set `Selectivity` with one of the forms described under the
`Selectivity` parameter.

### Attaching to an Obs Object

    CPUE(obs)   <- IndicesObs(CV = 0.3)
    Survey(obs) <- IndicesObs(CV = 0.2, Selectivity = "SBiomass")

    # index of ages 3-5
    Survey(obs) <- IndicesObs(Selectivity = c('3' = 1, '4' = 1, '5' = 1))

## See also

- [indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
  for the class definition and slot-level documentation.

- [`Obs()`](https://msetool.openmse.com/reference/Obs.md) for the
  enclosing observation model constructor.

- [`CalcResidualStats()`](https://msetool.openmse.com/reference/CalcResidualStats.md)
  for residual statistic computation.

- [`GenResiduals()`](https://msetool.openmse.com/reference/GenResiduals.md),
  [`ApplyAC()`](https://msetool.openmse.com/reference/ApplyAC.md) for
  projection error generation.

- [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) for
  conditioning the observation model on real data.

openMSE Technical Manual: [Simulated Data
Generation](https://docs.openmse.com/tech-observations.html#sec-tech-observations-simulation),
[Conditioning the Obs
Object](https://docs.openmse.com/mp-conditioning-obs.html)

Other obs:
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md),
[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md),
[`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md),
[`ExploitationObs()`](https://msetool.openmse.com/reference/ExploitationObs.md),
[`LifeHistoryObs()`](https://msetool.openmse.com/reference/LifeHistoryObs.md),
[`Obs()`](https://msetool.openmse.com/reference/Obs.md),
[`catchobs-class`](https://msetool.openmse.com/reference/catchobs-class.md),
[`compobs-class`](https://msetool.openmse.com/reference/compobs-class.md),
[`effortobs-class`](https://msetool.openmse.com/reference/effortobs-class.md),
[`exploitationobs-class`](https://msetool.openmse.com/reference/exploitationobs-class.md),
[`indicesobs-class`](https://msetool.openmse.com/reference/indicesobs-class.md),
[`lifehistoryobs-class`](https://msetool.openmse.com/reference/lifehistoryobs-class.md),
[`obs-class`](https://msetool.openmse.com/reference/obs-class.md)

## Examples

``` r
# Biomass CPUE with uniform 30% CV
io <- IndicesObs(CV = 0.3, Units = "Biomass")

# Stochastic CV — unique CV per simulation
io <- IndicesObs(CV = c(0.3, 0.05), Units = "Biomass")

# Spawning biomass survey using maturity as selectivity
survey_obs <- IndicesObs(CV = 0.2, Selectivity = "SBiomass", TruncSD = 3)

# Index covering only areas 1 and 2
io <- IndicesObs(CV = 0.25, Areas = c(1L, 2L))

# Attach to an obs object
obs <- Obs(CPUE   = IndicesObs(CV = 0.3),
           Survey = IndicesObs(CV = 0.2, Selectivity = "SBiomass"))

# Index catchability increasing 2% per year during the projection
io <- IndicesObs(CV = 0.3, qInc = 2)

# Creep drawn per simulation from a uniform distribution between 0 and 3%
io <- IndicesObs(CV = 0.3, qInc = c(0, 3))
qInc(io)
#> [1] 0 3

# Declining catchability
qInc(io) <- -1
```
