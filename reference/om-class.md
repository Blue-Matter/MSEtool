# The `om` S4 Class

The om defines a complete operating model (OM) specification for use in
Management Strategy Evaluation (MSE).

## Details

Direct construction via
[`methods::new()`](https://rdrr.io/r/methods/new.html) is not
recommended; use [`OM()`](https://msetool.openmse.com/reference/OM.md)
instead, which populates defaults and derives `Years`.

All slots can be accessed or replaced using functions matching the slot
name. See [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
full list. Slots belonging to sub-objects (`Stock`, `Fleet`, `Obs`,
`Imp`, `Data`) are accessed via their own constructors, which also serve
as pass-through accessors when called with an om argument.

## Slots

- `Name`:

  Character. Name of the operating model. See
  [`OM()`](https://msetool.openmse.com/reference/OM.md).

- `Agency`:

  Character. Name of the agency responsible for management. Supports
  Markdown. See [`OM()`](https://msetool.openmse.com/reference/OM.md).

- `Author`:

  Character vector. Name(s) of the author(s). See
  [`OM()`](https://msetool.openmse.com/reference/OM.md).

- `Email`:

  Character vector. Email address(es) corresponding to `Author`.
  Supports Markdown. See
  [`OM()`](https://msetool.openmse.com/reference/OM.md).

- `Region`:

  Character. Name of the geographic region of the fishery. See
  [`OM()`](https://msetool.openmse.com/reference/OM.md).

- `Latitude`:

  Numeric. Latitude (decimal degrees) of the centre of `Region`. See
  [`OM()`](https://msetool.openmse.com/reference/OM.md).

- `Longitude`:

  Numeric. Longitude (decimal degrees) of the centre of `Region`. See
  [`OM()`](https://msetool.openmse.com/reference/OM.md).

- `Sponsor`:

  Character. Organisation sponsoring development of the operating model.
  Supports Markdown. See
  [`OM()`](https://msetool.openmse.com/reference/OM.md).

- `nSim`:

  Positive integer. Number of stochastic simulations. See
  [`OM()`](https://msetool.openmse.com/reference/OM.md).

- `nYear`:

  Numeric. Number of historical years. See
  [`OM()`](https://msetool.openmse.com/reference/OM.md).

- `pYear`:

  Numeric. Number of projection years. See
  [`OM()`](https://msetool.openmse.com/reference/OM.md).

- `CurrentYear`:

  Integer. Final historical calendar year. See
  [`OM()`](https://msetool.openmse.com/reference/OM.md).

- `Seasons`:

  Integer. Number of seasons per year. See
  [`OM()`](https://msetool.openmse.com/reference/OM.md).

- `Years`:

  Numeric vector. Model time steps (including seasonal resolution if
  applicable). Derived from `nYear`, `pYear`, `CurrentYear`, and
  `Seasons` via
  [`CalcYears()`](https://msetool.openmse.com/reference/Years.md).
  Read-only; see
  [`Years()`](https://msetool.openmse.com/reference/Years.md).

- `RefSeason`:

  Integer vector or `NULL`. Only used for seasonal models
  (`Seasons > 1`). Season index/indices (`1..Seasons`) used as the
  reference snapshot(s) for reporting equilibrium reference points.
  `NULL` (default) auto-detects, independently per simulation, which
  season(s) have nonzero spawning contribution and averages the
  cross-sectional snapshot across them when more than one is detected.
  See
  [`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md).

- `RefEffortYears`:

  Numeric vector or `NULL`. Only used for seasonal models
  (`Seasons > 1`). One or more historical calendar years whose relative
  seasonal effort/catchability pattern is used to fix the seasonal shape
  of fishing mortality during per-recruit and MSY reference point
  optimization, decoupled from the year used for biological parameters.
  `NULL` (default) reuses the same year as the biological parameters.
  When more than one year is given, the per-season effort is averaged
  across those years before use. See
  [`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md).

- `Stock`:

  A [stock](https://msetool.openmse.com/reference/stock-class.md) object
  or named list of
  [stock](https://msetool.openmse.com/reference/stock-class.md) objects.
  See [`Stock()`](https://msetool.openmse.com/reference/Stock.md).

- `Fleet`:

  A hierarchical named list of
  [fleet](https://msetool.openmse.com/reference/fleet-class.md) objects
  indexed by stock then fleet. Each stock must have the same number of
  fleets. See
  [`Fleet()`](https://msetool.openmse.com/reference/Fleet.md).

- `Obs`:

  A hierarchical named list of
  [obs](https://msetool.openmse.com/reference/obs-class.md) objects
  indexed by stock complex, then by fleet or index. See
  [`Obs()`](https://msetool.openmse.com/reference/Obs.md).

- `Imp`:

  A hierarchical named list of
  [imp](https://msetool.openmse.com/reference/imp-class.md) objects
  indexed by stock complex, then by fleet. See
  [`Imp()`](https://msetool.openmse.com/reference/Imp.md).

- `Data`:

  A [data](https://msetool.openmse.com/reference/data-class.md) object,
  or a list of
  [data](https://msetool.openmse.com/reference/data-class.md) objects
  with one per stock complex, named by complex. See
  [`Data()`](https://msetool.openmse.com/reference/Data.md).

- `DataLag`:

  Integer. Number of years that data are lagged relative to management
  implementation. See
  [`DataLag()`](https://msetool.openmse.com/reference/DataLag.md).

- `CatchFrac`:

  List. Named list of length 0 or `nStock(OM)`. Each element is an
  `nSim` by `nFleet` matrix (or a single row recycled across sims)
  giving the fraction of catch taken by each fleet, with rows summing to

  1.  Only used when there is more than one fleet and a historical
      `Depletion@Final` target is set for at least one stock, in which
      case it is the target fleet split that catchability is calibrated
      to reproduce. If left unspecified for a stock, it is derived from
      relative Effort times Catchability in the final historical year.
      See
      [`FleetAllocation()`](https://msetool.openmse.com/reference/FleetAllocation.md).

- `FleetAllocation`:

  List. Named list of length 0 or the number of stock complexes. Each
  element is an `nSim` (or 1, recycled) by `nFleet` matrix, with rows
  summing to 1, controlling how the TAC is split among fleets during
  projection. If unspecified it falls back to `Allocation` (retained for
  backwards compatibility - see below), then `CatchFrac`, then the mean
  of removals over the last five historical years. See
  [`FleetAllocation()`](https://msetool.openmse.com/reference/FleetAllocation.md).

- `Allocation`:

  List. Deprecated alias for `FleetAllocation`, retained only so that
  objects saved before the rename still carry their data. If
  `FleetAllocation` is unset and `Allocation` is, its value is copied
  over during
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)/[`Project()`](https://msetool.openmse.com/reference/Project.md).
  Not user-facing, set `FleetAllocation` directly instead.

- `HistoricalWeight`:

  List. Named list of length 0 or the number of stock complexes. Each
  element is a named numeric vector over fleet names, values in `[0,1]`,
  giving the weight placed on the historical seasonal pattern (vs. the
  population abundance pattern) when `SeasonalAllocation` is derived.
  `1` (default) uses the historical pattern only. See
  [`SeasonalAllocation()`](https://msetool.openmse.com/reference/SeasonalAllocation.md).

- `SeasonalAllocation`:

  List. Named list of length 0 or the number of stock complexes. Each
  element is an `nSim` (or 1, recycled) by `Seasons` by `nFleet` array,
  each `[sim, , fleet]` column summing to 1, controlling how a
  periodically-set TAC is split across the seasons of the interval it
  covers. If unspecified it is derived from `HistoricalWeight`. See
  [`SeasonalAllocation()`](https://msetool.openmse.com/reference/SeasonalAllocation.md).

- `EffortAllocation`:

  List. Named list of length 0 or the number of stock complexes. Each
  element is an `nSim` (or 1, recycled) by `nFleet` matrix, with rows
  summing to 1, splitting a scalar absolute Effort recommendation among
  fleets. If unspecified it falls back to to mean relative effort over
  the last five historical years. See
  [`EffortAllocation()`](https://msetool.openmse.com/reference/EffortAllocation.md).

- `EFactor`:

  List. Deprecated alias for `EffortAllocation`, retained only so that
  objects saved before the rename still carry their data. If
  `EffortAllocation` is unset and `EFactor` is, its value is copied over
  during
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)/[`Project()`](https://msetool.openmse.com/reference/Project.md).
  Set `EffortAllocation` directly instead.

- `Complexes`:

  List. Defines stock complexes for data aggregation and management. See
  [`OM()`](https://msetool.openmse.com/reference/OM.md).

- `Herm`:

  A list of
  [stocktransition](https://msetool.openmse.com/reference/stocktransition-class.md)
  objects (built via
  [`Herm()`](https://msetool.openmse.com/reference/Herm.md)), one per
  `From`/`To` stock pair, defining age-dependent reclassification of
  individuals between stocks (e.g. sequential hermaphroditism). See
  [`OM()`](https://msetool.openmse.com/reference/OM.md).

- `Relations`:

  List. Biological or ecological relationships among stocks. Not used:
  relationships among stocks are not modelled, and
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)
  records a warning in the log (see
  [`Log()`](https://msetool.openmse.com/reference/Log.md)) when it is
  not empty. See [`OM()`](https://msetool.openmse.com/reference/OM.md).

- `StockTargeting`:

  A
  [stocktargeting](https://msetool.openmse.com/reference/stocktargeting-class.md)
  object. Defines fleet-level stock targeting weights and deviations.
  Built by
  [`StockTargeting()`](https://msetool.openmse.com/reference/StockTargeting.md)
  when the OM is populated.

- `Interval`:

  Numeric scalar or named numeric vector. Management update interval in
  years (regardless of `Seasons` - e.g. `Interval = 1` always means
  "once a year"), optionally per-MP via names. An MP's `Interval`
  attribute is used for MPs not named. MPs that need to be called at
  every timestep of a seasonal OM (e.g. because they return a
  season-specific value derived directly from history) should declare
  `attr(mp, 'EverySeason') <- TRUE` instead of relying on a small
  `Interval` value. See
  [`Interval()`](https://msetool.openmse.com/reference/Interval.md) for
  the order in which these apply.

- `MPStartYear`:

  Numeric or `NULL`. First calendar year in which MPs are applied.
  Projection years before `MPStartYear` are "interim" years - the MP is
  not called, and advice is instead built from `InterimAdvice`. `NULL`
  (default) means MPs start in the first projection year. See
  [`InterimAdvice()`](https://msetool.openmse.com/reference/InterimAdvice.md).

- `InterimAdvice`:

  A `data.frame` or `NULL`. Analyst-supplied fixed or stochastic
  TAC/Effort values for interim years (before `MPStartYear`). See
  [`InterimAdvice()`](https://msetool.openmse.com/reference/InterimAdvice.md)
  for the required columns.

- `nReps`:

  Positive integer. Number of stochastic replicates for management
  advice. See [`OM()`](https://msetool.openmse.com/reference/OM.md). Not
  used in simulations.

- `pStar`:

  Numeric. Percentile applied to stochastic management advice. See
  [`OM()`](https://msetool.openmse.com/reference/OM.md). Not used in
  simulations.

- `maxF`:

  Numeric. Maximum allowable instantaneous fishing mortality. See
  [`OM()`](https://msetool.openmse.com/reference/OM.md).

- `Seed`:

  Integer. Random number generator seed. See
  [`OM()`](https://msetool.openmse.com/reference/OM.md).

- `Control`:

  Named list of operating model control settings. See
  [OMControl](https://msetool.openmse.com/reference/OMControl.md).

- `Misc`:

  List. Miscellaneous objects or developer-use components.

- `Log`:

  `list`. Internal named list storing diagnostics, warnings, and
  assumptions recorded during processing. See
  [`Log()`](https://msetool.openmse.com/reference/Log.md). Not intended
  for direct user access.

- `Source`:

  Character. References to data sources or documentation. Supports
  Markdown. See [`OM()`](https://msetool.openmse.com/reference/OM.md).

## See also

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  constructor and slot accessors.

- [`Stock()`](https://msetool.openmse.com/reference/Stock.md),
  [`Fleet()`](https://msetool.openmse.com/reference/Fleet.md),
  [`Obs()`](https://msetool.openmse.com/reference/Obs.md),
  [`Imp()`](https://msetool.openmse.com/reference/Imp.md),
  [`Data()`](https://msetool.openmse.com/reference/Data.md) for
  sub-object constructors and their pass-through accessors.

- [`Years()`](https://msetool.openmse.com/reference/Years.md),
  [`CalcYears()`](https://msetool.openmse.com/reference/Years.md) for
  the derived time-step vector.

- [`StockTargeting()`](https://msetool.openmse.com/reference/StockTargeting.md)
  for the stock targeting sub-object.

- [`Log()`](https://msetool.openmse.com/reference/Log.md) for accessing
  runtime diagnostics.

- [`runMSE()`](https://msetool.openmse.com/reference/runMSE.md),
  [`PopulateOM()`](https://msetool.openmse.com/reference/PopulateOM.md)
  for downstream use of the operating model.

openMSE Technical Manual: [The Operating Model: Classes and
Components](https://docs.openmse.com/overview-objects.html)

Other om:
[`CatchFrac()`](https://msetool.openmse.com/reference/FleetAllocation.md),
[`ComplexOM`](https://msetool.openmse.com/reference/ComplexOM.md),
[`Complexes()`](https://msetool.openmse.com/reference/Complexes.md),
[`DataLag()`](https://msetool.openmse.com/reference/DataLag.md),
[`EffortAllocation()`](https://msetool.openmse.com/reference/EffortAllocation.md),
[`Herm()`](https://msetool.openmse.com/reference/Herm.md),
[`HermOM`](https://msetool.openmse.com/reference/HermOM.md),
[`HistoricalWeight()`](https://msetool.openmse.com/reference/SeasonalAllocation.md),
[`InterimAdvice()`](https://msetool.openmse.com/reference/InterimAdvice.md),
[`Interval()`](https://msetool.openmse.com/reference/Interval.md),
[`MPStartYear()`](https://msetool.openmse.com/reference/MPStartYear.md),
[`MultiStockOM`](https://msetool.openmse.com/reference/MultiStockOM.md),
[`OM()`](https://msetool.openmse.com/reference/OM.md),
[`OMControl`](https://msetool.openmse.com/reference/OMControl.md),
[`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md),
[`SeasonalSpatialOM`](https://msetool.openmse.com/reference/SeasonalSpatialOM.md),
[`SingleStockOM`](https://msetool.openmse.com/reference/SingleStockOM.md),
[`StockTargeting()`](https://msetool.openmse.com/reference/StockTargeting.md),
[`TwoFleetOM`](https://msetool.openmse.com/reference/TwoFleetOM.md),
[`stocktransition-class`](https://msetool.openmse.com/reference/stocktransition-class.md)
