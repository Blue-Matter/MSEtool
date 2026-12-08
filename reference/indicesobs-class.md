# The `indicesobs` S4 Class

Defines the observation error structure for abundance or biomass indices
(CPUE or survey). Used in the `CPUE` and `Survey` slots of an
[obs](https://msetool.openmse.com/reference/obs-class.md) object.
Objects are typically created via
[`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md),
which documents all parameters in detail.

## Slots

- `CV`:

  `numeric` or `NULL`. Coefficient of variation of index observation
  error. See
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).

- `Error`:

  `numeric` array or `NULL`. Lognormal observation error multipliers
  (`nSim x nYear`). May be supplied directly via
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md),
  generated stochastically from `CV`, or estimated from real data during
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md). See
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).

- `Beta`:

  `numeric` array or `NULL`. Hyperstability/hyperdepletion parameter:
  `Observed_t = Efficiency * NomIndex_t^Beta * Error_t`. `NULL`
  (default) is `Beta = 1` (proportional); otherwise estimated per
  simulation when conditioned on real data and
  `SimControl(EstimateBeta = TRUE)`, unless already supplied. See
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).

- `AC`:

  `numeric` array or `NULL`. Lag-1 autocorrelation of index residuals,
  one value per simulation, within (-1, 1) exclusive. When supplied by
  the user, used for projection years in place of the value estimated
  during conditioning. See
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).

- `Years`:

  `numeric` or `NULL`. Calendar years over which the observation error
  is conditioned. See
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).

- `Areas`:

  `numeric` or `NULL`. Integer indices of the spatial areas contributing
  to this index. See
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).

- `Units`:

  `character` or `NULL`. Units of the index (`"Biomass"`, `"Number"`, or
  `"Recruitment"`). See
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).

- `Selectivity`:

  `array`, `character`, `numeric`, or `list`. Selectivity-at-age of this
  index. See
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).

- `Type`:

  `character`. Index type identifier. See
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).

- `Ref`:

  `numeric` array or `NULL`. Multiplier on the reference index value,
  one per simulation. See
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).

- `DataCV`:

  `numeric` or `NULL`. Coefficient of variation reported with the
  generated data. See
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).

- `Efficiency`:

  `numeric` array or `NULL`. Catchability coefficient `q` relating the
  nominal index to the population quantity, one per simulation.
  Calculated internally when generating simulated index data or
  conditioning on real index data (see
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md));
  not set by the user.

- `qInc`:

  `numeric` array or `NULL`. Annual percentage change in index
  catchability during projection years, one value per simulation. See
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).

- `TruncSD`:

  `numeric(1)` or `NULL`. Number of standard deviations at which the
  log-scale innovations of the generated observation errors are
  truncated. `NULL` is `3`; `Inf` is no truncation. See
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).

- `MaxGap`:

  `numeric(1)` or `NULL`. Largest number of calendar years between the
  last historical observation and the last historical year for which the
  index is generated in projection years. `NULL` is `5`. See
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).

- `Stats`:

  `data.frame` or `NULL`. Residual statistics computed during
  conditioning by
  [`CalcResidualStats()`](https://msetool.openmse.com/reference/CalcResidualStats.md).
  Contains columns `Sim`, `AC` (lag-1 autocorrelation), `SD` (standard
  deviation), and `NA_Season` (a list-column of seasons with no
  observations). Populated internally; not set by the user.

- `Misc`:

  `list`. Miscellaneous additional objects. When `Beta` is conditioned
  on real data, `Misc$BetaFit` holds the per-simulation fit diagnostics
  from
  [`EstimateBeta()`](https://msetool.openmse.com/reference/EstimateBeta.md):
  `SE_Beta`, `CI_Lower`, `CI_Upper`, `R2`, `PValue`, `nPoints`, and
  `Status`. See
  [`IndexFitTable()`](https://msetool.openmse.com/reference/IndexFitTable.md).
  `Misc$UserSupplied` names the slots set by the user before population.

## See also

- [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md)
  for the constructor and full parameter documentation.

- [obs](https://msetool.openmse.com/reference/obs-class.md) for the
  enclosing observation model object.

- [`CalcResidualStats()`](https://msetool.openmse.com/reference/CalcResidualStats.md)
  for how `Stats` is computed.

Other obs:
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md),
[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md),
[`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md),
[`ExploitationObs()`](https://msetool.openmse.com/reference/ExploitationObs.md),
[`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md),
[`LifeHistoryObs()`](https://msetool.openmse.com/reference/LifeHistoryObs.md),
[`Obs()`](https://msetool.openmse.com/reference/Obs.md),
[`catchobs-class`](https://msetool.openmse.com/reference/catchobs-class.md),
[`compobs-class`](https://msetool.openmse.com/reference/compobs-class.md),
[`effortobs-class`](https://msetool.openmse.com/reference/effortobs-class.md),
[`exploitationobs-class`](https://msetool.openmse.com/reference/exploitationobs-class.md),
[`lifehistoryobs-class`](https://msetool.openmse.com/reference/lifehistoryobs-class.md),
[`obs-class`](https://msetool.openmse.com/reference/obs-class.md)
