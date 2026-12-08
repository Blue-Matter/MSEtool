# The `effortobs` S4 Class

Defines the observation error structure for fishing effort data. Used in
the `Effort` slot of an
[obs](https://msetool.openmse.com/reference/obs-class.md) object.
Objects are typically created via
[`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md),
which documents all parameters in detail.

## Slots

- `CV`:

  `numeric` or `NULL`. Coefficient of variation of effort observation
  error. See
  [`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md).

- `Error`:

  `numeric` array or `NULL`. Realised lognormal observation error
  multipliers (`nSim x nYear`). Populated internally during simulation;
  see
  [`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md).

- `Bias`:

  `numeric` or `NULL`. Multiplicative observation bias. See
  [`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md).

- `Years`:

  `numeric` or `NULL`. Calendar years over which the observation error
  is conditioned. See
  [`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md).

- `Units`:

  `character` or `NULL`. Units of fishing effort (e.g., `"hours"`,
  `"trips"`). See
  [`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md).

- `Ref`:

  `numeric` array or `NULL`. Reference effort values, one per
  simulation. See
  [`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md).

- `DataCV`:

  `numeric` or `NULL`. Coefficient of variation reported with the
  generated data. See
  [`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md).

- `ByArea`:

  `logical`. `TRUE` to simulate data by area. See
  [`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md).

- `Misc`:

  `list`. Miscellaneous additional objects. `Misc$UserSupplied` names
  the slots set by the user before population.

## See also

[`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md) for
the constructor and full parameter documentation.
[obs](https://msetool.openmse.com/reference/obs-class.md) for the
enclosing observation model object.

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
[`exploitationobs-class`](https://msetool.openmse.com/reference/exploitationobs-class.md),
[`indicesobs-class`](https://msetool.openmse.com/reference/indicesobs-class.md),
[`lifehistoryobs-class`](https://msetool.openmse.com/reference/lifehistoryobs-class.md),
[`obs-class`](https://msetool.openmse.com/reference/obs-class.md)
