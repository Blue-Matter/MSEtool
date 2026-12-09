# Performance Metrics

`PM_*` functions evaluate a performance metric against an
[mse](https://msetool.openmse.com/reference/mse-class.md) object, or a
`list` of [mse](https://msetool.openmse.com/reference/mse-class.md)
objects (combined via
[`CombineMSE()`](https://msetool.openmse.com/reference/CombineMSE.md)
before calculation, so simulations from every list element are pooled
and treated as one analysis). See
[PM-equations](https://msetool.openmse.com/reference/PM-equations.md)
for the mathematical definition of each metric.

## Usage

``` r
PM_FFMSY(object, Ref = 1, Years = NULL, silent = TRUE)

PM_SBSBMSY(object, Ref = 1, Years = NULL, silent = TRUE)

PM_SPSPMSY(object, Ref = 1, Years = NULL, silent = TRUE)

PM_SBSB0(
  object,
  Ref = 0.2,
  type = c("Equilibrium", "Dynamic"),
  Years = NULL,
  silent = TRUE
)

PM_SPSP0(
  object,
  Ref = 0.2,
  type = c("Equilibrium", "Dynamic"),
  Years = NULL,
  silent = TRUE
)

PM_Kobe(
  object,
  Quadrant = c("green", "red", "yellow", "orange"),
  Definition = c("SBiomass", "SProduction"),
  Years = NULL,
  silent = TRUE
)

PM_Status(
  object,
  Definition = c("SBiomass", "SProduction"),
  Years = NULL,
  silent = TRUE
)

PM_Red(
  object,
  Definition = c("SBiomass", "SProduction"),
  Years = NULL,
  silent = TRUE
)

PM_MinStatus(
  object,
  Reference = c("MSY", "Unfished"),
  Definition = c("SBiomass", "SProduction"),
  type = c("Equilibrium", "Dynamic"),
  Years = NULL,
  silent = TRUE
)

PM_SBSBlim(
  object,
  Lim,
  Reference = c("MSY", "Unfished"),
  type = c("Equilibrium", "Dynamic"),
  Years = NULL,
  silent = TRUE
)

PM_SPSPlim(
  object,
  Lim,
  Reference = c("MSY", "Unfished"),
  type = c("Equilibrium", "Dynamic"),
  Years = NULL,
  silent = TRUE
)

PM_Safety(
  object,
  Lim,
  Definition = c("SBiomass", "SProduction"),
  Reference = c("MSY", "Unfished"),
  type = c("Equilibrium", "Dynamic"),
  Years = NULL,
  silent = TRUE
)

PM_Rebuild(
  object,
  Year,
  Target = NULL,
  Reference = c("MSY", "Unfished"),
  type = c("Equilibrium", "Dynamic"),
  silent = TRUE
)

PM_Removals(object, Years = NULL, Stocks = NULL, silent = TRUE)

PM_Landings(object, Years = NULL, Stocks = NULL, silent = TRUE)

PM_Yield(
  object,
  Years = NULL,
  Stocks = NULL,
  Type = c("Removals", "Landings"),
  silent = TRUE
)

PM_LogYield(
  object,
  Years = NULL,
  Stocks = NULL,
  Type = c("Landings", "Removals"),
  Floor = 0.001,
  silent = TRUE
)

PM_RelYield(object, Ref = NULL, Years = NULL, Stocks = NULL, silent = TRUE)

PM_AAVY(
  object,
  Type = c("TAC", "Removals", "Landings"),
  Years = NULL,
  Stocks = NULL,
  IncludeFirst = FALSE,
  silent = TRUE
)

PM_AAVE(object, Years = NULL, Fleets = NULL, silent = TRUE)

PM_Stability(
  object,
  Threshold,
  Type = c("TAC", "Removals", "Landings"),
  Years = NULL,
  Stocks = NULL,
  IncludeFirst = FALSE,
  silent = TRUE
)

PM_TACLimited(
  object,
  DeltaUp = NULL,
  DeltaDown = NULL,
  IncludeFirst = TRUE,
  Years = NULL,
  Stocks = NULL,
  tol = 1e-06,
  silent = TRUE
)

PM_TACAttained(object, Years = NULL, Stocks = NULL, silent = TRUE)
```

## Arguments

- object:

  An [mse](https://msetool.openmse.com/reference/mse-class.md) object,
  or a `list` of
  [mse](https://msetool.openmse.com/reference/mse-class.md) objects.

- Ref:

  Numeric, or `NULL`. Reference/threshold value for the probability
  metric of `PM_FFMSY`, `PM_SBSBMSY`, and `PM_SPSPMSY` (default `1`),
  and `PM_SBSB0` and `PM_SPSP0` (default `0.2`). Pass `Ref = NULL`
  instead to get the mean projected ratio itself (`Stat` averaged across
  simulations, on its natural scale) rather than a probability against a
  threshold – `Prob` is left `NA` in that case, consistent with other
  natural-scale metrics such as `PM_Yield()`.

- Years:

  Numeric vector of projection years to evaluate over. Default `NULL`
  uses all projection years in which the MP was active, i.e. excluding
  any "interim" years before `OM@MPStartYear` (see
  [om](https://msetool.openmse.com/reference/om-class.md)).

- silent:

  Logical. Suppress the
  [`CombineMSE()`](https://msetool.openmse.com/reference/CombineMSE.md)
  summary message when `object` is a `list`. Default `TRUE`.

- type:

  Character. The unfished reference level of `PM_SBSB0`, `PM_SPSP0`, and
  the metrics with `Reference = "Unfished"`: `"Equilibrium"` (`SB0`,
  default) or `"Dynamic"` (`dSB0`). Ignored when `Reference = "MSY"`.

- Quadrant:

  Character. The Kobe quadrant of `PM_Kobe`: `"green"`, `"red"`,
  `"yellow"`, or `"orange"`. See Details.

- Definition:

  Character. Which stock-status metric to use in `PM_Status`, `PM_Kobe`,
  `PM_Red`, `PM_MinStatus`, and `PM_Safety`: `"SBiomass"` (spawning
  biomass, default) or `"SProduction"` (spawning production).

- Reference:

  Character. The reference point of `PM_MinStatus`, `PM_SBSBlim`,
  `PM_SPSPlim`, `PM_Safety`, and `PM_Rebuild`: `"MSY"` (`SBMSY`/`SPMSY`,
  default) or `"Unfished"` (unfished spawning biomass or production,
  `SB0`/`SP0`).

- Lim:

  Numeric, or a named numeric vector keyed by stock name. Limit
  reference point, expressed as a fraction of the reference level
  selected by `Reference` – e.g. `Lim = 0.5` tests against half of
  `SBMSY`, and `Lim = 0.2` with `Reference = "Unfished"` against 20% of
  `SB0`.

- Year:

  Numeric. The single projection year in which to evaluate rebuilding,
  used by `PM_Rebuild`.

- Target:

  Numeric. Rebuilding target of `PM_Rebuild`, expressed as a multiple of
  the reference level selected by `Reference`. Default `NULL` is `1` for
  `Reference = "MSY"`; required for `Reference = "Unfished"`.

- Stocks:

  Character vector of stock names to include. Default `NULL` uses the
  automatic complex/spawning-stock grouping described above.

- Type:

  Character. For `PM_Yield`, which catch metric to report: `"Removals"`
  (landings + discards, default) or `"Landings"`. For
  `PM_AAVY`/`PM_Stability`, which series to assess interval-to-interval
  variability in: `"TAC"` (the MP's recommendation, default),
  `"Removals"`, or `"Landings"`.

- Floor:

  Positive number. In `PM_LogYield`, catches are floored at `Floor`
  times the simulation's mean historical catch before taking logs, so a
  zero catch has a finite log. Default `1e-3`.

- IncludeFirst:

  Logical. In `PM_AAVY`, `PM_Stability`, and `PM_TACLimited`, include
  the change from the value in effect before the first management cycle
  in `Years` to the first value: for the first cycle in which the MPs
  are active, the TAC in the last time step before `OM@MPStartYear`
  (e.g. an interim TAC), or, if there is none, the removals (or
  landings) in the calendar year before. Default `FALSE` (`TRUE` for
  `PM_TACLimited`).

- Fleets:

  Character vector of fleet names to include in `PM_AAVE`. Default
  `NULL` uses all fleets.

- Threshold:

  Numeric. Maximum acceptable interval-to-interval change in the series
  selected by `Type`, used by `PM_Stability`.

- DeltaUp, DeltaDown:

  `NULL` (default), a number, or a named numeric vector (one value per
  MP). The maximum proportional TAC increase and decrease in
  `PM_TACLimited`, overriding the `DeltaUp[2]`/`DeltaDown[2]` of the
  MPs.

- tol:

  Numeric. Tolerance of `PM_TACLimited`: a change within `tol` of the
  limit is at the limit. Default `1e-6`.

## Value

A [pm](https://msetool.openmse.com/reference/pm-class.md) object.

## Details

`PM_Removals`, `PM_Landings` (and `PM_Yield`, which is a thin wrapper
around the two), `PM_LogYield`, `PM_RelYield`, `PM_AAVY`, and
`PM_Stability` sum their series (TAC, removals, or landings) over the
stocks in each `OM@Complexes` group by default; pass `Stocks` to
override with an explicit set of stock names.

`PM_FFMSY` and `PM_Status` are evaluated at the *complex* level
(`OM@Complexes`), not per stock, because `FMSY` is a single value
optimised jointly across a complex's member stocks (see
[`F_FMSY()`](https://msetool.openmse.com/reference/relative_ref.md)).

`PM_Status` sums the status metric and its MSY reference point across
each complex's spawning stock(s) before dividing, so both sides of the
joint status test are assessed at the same aggregation level rather than
pairing a per-stock ratio with an identical, complex-wide F flag.

`PM_Kobe` is the probability of being in one quadrant of the Kobe plot,
evaluated at the complex level in the same way as `PM_Status`. The four
quadrants partition every year: `"green"` (`SB > SBMSY` and `F < FMSY`),
`"red"` (`SB < SBMSY` and `F > FMSY`), `"yellow"` (`SB <= SBMSY` and
`F <= FMSY`), and `"orange"` (all other years: `SB >= SBMSY` and
`F >= FMSY`, excluding the green and red quadrants). `PM_Status` is the
green quadrant and `PM_Red` the red quadrant.

`PM_MinStatus` is the lowest annual stock status in each simulation over
`Years`, relative to `SBMSY` (`Reference = "MSY"`) or to the unfished
spawning biomass `SB0` (`Reference = "Unfished"`), at the complex level.
It is a statistic, not a probability (`Prob` is `NA`).

`PM_SBSB0` and `PM_SPSP0` are spawning biomass and spawning production
relative to the unfished level, per spawning stock. `PM_SBSBlim`,
`PM_SPSPlim`, `PM_Safety`, and `PM_Rebuild` are relative to `SBMSY` by
default, or to the unfished level with `Reference = "Unfished"`. For all
unfished-based metrics, `type = "Equilibrium"` (default) uses the
equilibrium unfished level `SB0`, and `type = "Dynamic"` uses the
dynamic unfished level `dSB0`, the spawning biomass of the population
projected with no fishing and the same recruitment deviations (see
[`CalcUnfished_Dynamic()`](https://msetool.openmse.com/reference/CalcUnfished_Dynamic.md)).
`dSB0` is calculated for every historical and projection year, so the
status in each year is relative to `dSB0` in the same year.

`PM_TACLimited` is the proportion of management cycles in each
simulation in which the change in the TAC is at the maximum allowed by
the MP: increases are compared with `DeltaUp[2]` and decreases with
`DeltaDown[2]` (see
[`ConstrainTAC()`](https://msetool.openmse.com/reference/ConstrainTAC.md)).
The limits are the defaults of the `DeltaUp` and `DeltaDown` arguments
of each MP (e.g. as set with
[`SetMPArgs()`](https://msetool.openmse.com/reference/SetMPArgs.md))
unless given in `DeltaUp`/`DeltaDown`. MPs with no limits, or no TAC,
are `NA`.

`PM_TACAttained` is the proportion of years in each simulation in which
the TAC was caught, at the complex level. A fleet that cannot catch its
share of the TAC fishes at its effort ceiling (see
[`TACAttainment()`](https://msetool.openmse.com/reference/TACAttainment.md));
`Stat` is the catch as a proportion of the TAC, summed over fleets (and
over seasons within each calendar year in seasonal models). Years with
no TAC are excluded; MPs with no TAC are `NA`.

`PM_Status`, `PM_Kobe`, `PM_MinStatus`, and `PM_Safety` accept a
`Definition` argument selecting whether stock status is assessed on
spawning biomass
([`SBiomass()`](https://msetool.openmse.com/reference/bio_timeseries.md),
the default) or spawning production
([`SProduction()`](https://msetool.openmse.com/reference/bio_timeseries.md)).
`PM_SBSBMSY`/`PM_SBSBlim` and `PM_SPSPMSY`/`PM_SPSPlim` are the
corresponding single-metric, non-switchable counterparts for spawning
biomass and spawning production respectively.

In seasonal models (`Seasons > 1`), the metrics based on MSY reference
points (`PM_FFMSY`, `PM_SBSBMSY`, `PM_SPSPMSY`, `PM_Status`, `PM_Kobe`,
`PM_MinStatus`, `PM_SBSBlim`, `PM_SPSPlim`, `PM_Safety`, and
`PM_Rebuild`) are evaluated on annual status per calendar year, as
returned by
[`F_FMSY()`](https://msetool.openmse.com/reference/relative_ref.md),
[`SB_SBMSY()`](https://msetool.openmse.com/reference/relative_ref.md),
and
[`SP_SPMSY()`](https://msetool.openmse.com/reference/relative_ref.md),
and `Years`/`Year` refer to calendar years. `PM_SBSB0`, `PM_SPSP0`, and
the metrics with `Reference = "Unfished"` use the ratio to unfished
spawning biomass in the reference season of each year (see
[`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md)),
the season used for `SB/SBMSY`. The catch-based metrics (`PM_Yield`,
`PM_Removals`, `PM_Landings`, `PM_LogYield`, `PM_RelYield`, and
`PM_AAVY`/`PM_Stability` with `Type = "Removals"` or `"Landings"`) use
annual catch, summed over the seasons of each complete calendar year. In
all metrics, `Years` refers to calendar years; see
[`PMYears()`](https://msetool.openmse.com/reference/PMYears.md) for the
years in which the MPs are active, or a window of them.

## See also

[PM-equations](https://msetool.openmse.com/reference/PM-equations.md)
for the mathematical definition of each metric.

openMSE Technical Manual: [An Example
MSE](https://docs.openmse.com/start-example-mse.html)

openMSE Technical Manual: [Built-In
Metrics](https://docs.openmse.com/results-performance-metrics.html#sec-performance-builtin)
