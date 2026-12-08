# The `catchobs` S4 Class

Defines the observation error structure for landed or discarded catch
data. Used in the `Landings` and `Discards` slots of an
[obs](https://msetool.openmse.com/reference/obs-class.md) object.
Objects are typically created via
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md), which
documents all parameters in detail.

## Slots

- `CV`:

  `numeric` or `NULL`. Coefficient of variation of catch observation
  error. See
  [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md).

- `Error`:

  `numeric` array or `NULL`. Realised lognormal observation error
  multipliers (`nSim x nYear`). Populated internally during conditioning
  or simulation; see
  [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md).

- `Bias`:

  `numeric` or `NULL`. Multiplicative observation bias. See
  [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md).

- `Years`:

  `numeric` or `NULL`. Calendar years over which the observation error
  is conditioned. See
  [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md).

- `Units`:

  `character` or `NULL`. Units of catch: `"Biomass"`, `"Number"`, or a
  mass or count unit (e.g. `"t"`, `"kg"`, `"n"`). See
  [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md).

- `Ref`:

  `numeric` array or `NULL`. Reference catch values, one per simulation.
  See [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md).

- `DataCV`:

  `numeric` or `NULL`. Coefficient of variation reported with the
  generated data. See
  [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md).

- `ByArea`:

  `logical`. `TRUE` to simulate data by area. See
  [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md).

- `Misc`:

  `list`. Miscellaneous additional objects. `Misc$UserSupplied` names
  the slots set by the user before population.

## See also

- [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md) for
  the constructor and full parameter documentation.

- [obs](https://msetool.openmse.com/reference/obs-class.md) for the
  enclosing observation model object.

Other obs:
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md),
[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md),
[`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md),
[`ExploitationObs()`](https://msetool.openmse.com/reference/ExploitationObs.md),
[`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md),
[`LifeHistoryObs()`](https://msetool.openmse.com/reference/LifeHistoryObs.md),
[`Obs()`](https://msetool.openmse.com/reference/Obs.md),
[`compobs-class`](https://msetool.openmse.com/reference/compobs-class.md),
[`effortobs-class`](https://msetool.openmse.com/reference/effortobs-class.md),
[`exploitationobs-class`](https://msetool.openmse.com/reference/exploitationobs-class.md),
[`indicesobs-class`](https://msetool.openmse.com/reference/indicesobs-class.md),
[`lifehistoryobs-class`](https://msetool.openmse.com/reference/lifehistoryobs-class.md),
[`obs-class`](https://msetool.openmse.com/reference/obs-class.md)
