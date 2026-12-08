# The `compobs` S4 Class

Defines the observation error structure for age or length composition
data (catch-at-age, catch-at-length). Used in the `LandingsAtAge`,
`DiscardsAtAge`, `LandingsAtSize`, and `DiscardsAtSize` slots of an
[obs](https://msetool.openmse.com/reference/obs-class.md) object.
Objects are typically created via
[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md), which
documents all parameters and accepted input forms in detail.

## Details

### Composition generation model

A composition of `SampleSize` fish is drawn with expected proportions
proportional to \\q_b \exp(\mathrm{Shift}\_b)\\, where \\\mathbf{q}\\ is
the OM-predicted composition, and with the variance of a multinomial
sample of `Theta * ESS` fish: a multinomial draw when `Theta * ESS` is
at least `SampleSize`, and a Dirichlet-multinomial draw otherwise. See
the Details of
[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md) for the
full model.

### Note on large compositional shifts

When observed compositions differ substantially from OM-predicted
compositions (e.g. a length distribution shifted far left or right, or
with markedly different spread), conditioning will produce large values
in `Shift`. These are treated as observation error rather than model
mis-specification — an assumption that should be evaluated carefully.
See the technical manual for a full discussion of this assumption and
its implications for simulation performance.

## Slots

- `SampleSize`:

  `numeric` or `NULL`. Nominal sample size (number of fish aged or
  measured) applied when drawing the final multinomial sample. Accepted
  input forms are documented in
  [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md). After
  population by
  [`PopulateCompObs()`](https://msetool.openmse.com/reference/PopulateCompObs.md),
  stored as a named `[nSim x nYear]` array. A value of 0 gives no
  composition sample in that year. `NULL` (default) suppresses
  composition data generation for this data type;
  [`EmptyObject()`](https://msetool.openmse.com/reference/EmptyObject.md)
  returns `TRUE` when `SampleSize` is `NULL`.

- `ESS`:

  `numeric` or `NULL`. Effective sample size: the generated proportions
  have the variance of a multinomial sample of `ESS` fish. Accepted
  input forms are the same as for `SampleSize`; see
  [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md). After
  population, stored as a named `[nSim x nYear]` array. `NULL` (default)
  uses `SampleSize`, giving a multinomial sample.

- `Theta`:

  `numeric` or `NULL`. Multiplier on `ESS`, in `(0, 1]`; the effective
  sample size is `Theta * ESS`. `NULL` (default) is `1`. Accepted input
  forms are the same as for `SampleSize`; see
  [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md). After
  population, stored as a named `[nSim x nYear]` array.

- `Years`:

  `numeric` vector or `NULL`. Calendar years of observed composition
  data to be used during the conditioning step. `NULL` (default) uses
  all available historical years during conditioning.

- `Shift`:

  `numeric` or `NULL`. Systematic per-bin offset on the log scale
  applied to the OM-predicted proportions before drawing, capturing
  directional bias between observed and OM-predicted compositions. Only
  differences in `Shift` between bins change the expected composition.
  After population by
  [`PopulateCompObs()`](https://msetool.openmse.com/reference/PopulateCompObs.md),
  stored as a named `[nSim x nYear x nBin]` array. `NULL` (default)
  applies no shift. When conditioning on real data, `Shift` is estimated
  from the observed and OM-predicted compositions, and a user-supplied
  `Shift` replaces it in all projection years. See
  [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md).

- `MaxGap`:

  `numeric(1)` or `NULL`. Largest number of calendar years between the
  fleet's last historical observation and the last historical year for
  which compositions are generated in projection years. `NULL` is `5`.
  See [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md).

- `Joint`:

  `logical(1)`. `TRUE` when the compositions this object generates for
  one stock are drawn as one sample with those of the other stocks of
  the complex whose objects are also `Joint` (for example, female and
  male compositions sampled together). Applies when the slot of the
  [obs](https://msetool.openmse.com/reference/obs-class.md) object is a
  list named by stock. Default `FALSE`.

- `ByArea`:

  `logical(1)`. `TRUE` to simulate compositions by area. See
  [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md).
  Default `FALSE`.

- `Misc`:

  `list`. Reserved for internal use. `Misc$UserSupplied` names the slots
  set by the user before population.

## See also

- [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md) for
  the constructor and full parameter documentation.

- [`PopulateCompObs()`](https://msetool.openmse.com/reference/PopulateCompObs.md)
  for the population function.

- [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) for
  conditioning the observation model on real data.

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
[`catchobs-class`](https://msetool.openmse.com/reference/catchobs-class.md),
[`effortobs-class`](https://msetool.openmse.com/reference/effortobs-class.md),
[`exploitationobs-class`](https://msetool.openmse.com/reference/exploitationobs-class.md),
[`indicesobs-class`](https://msetool.openmse.com/reference/indicesobs-class.md),
[`lifehistoryobs-class`](https://msetool.openmse.com/reference/lifehistoryobs-class.md),
[`obs-class`](https://msetool.openmse.com/reference/obs-class.md)
