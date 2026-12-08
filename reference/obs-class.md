# The `obs` S4 Class

Defines the observation error structure applied to each data type in the
operating model. Each slot contains a sub-object specifying bias, CV,
and sampling structure for one category of observed data. Objects are
typically created via the
[`Obs()`](https://msetool.openmse.com/reference/Obs.md) constructor,
which documents all parameters in detail.

## Details

An `obs` object defines how each data type is observed, i.e., the error
structure (CV, bias, selectivity). Observed values are held in
[data](https://msetool.openmse.com/reference/data-class.md) objects
stored in `OM@Data`, `Hist@Data`, and `MSE@PPD`.

`OM@Obs` is a two-level named list indexed first by stock complex, then
by fleet or index name:

    OM@Obs[[stock_complex]][[fleet_name]]  →  obs-class object

Stock complexes aggregate stocks whose data are reported together (e.g.,
combined landings across species). This indexing mirrors `OM@Data`.

The slots `Effort`, `Landings`, `Discards`, `CPUE`, `Survey`,
`LandingsAtAge`, `DiscardsAtAge`, `LandingsAtSize`, and `DiscardsAtSize`
are populated with empty sub-objects by
[`Obs()`](https://msetool.openmse.com/reference/Obs.md) when not
supplied. The `LifeHistory` and `Exploitation` slots generate
`Data@LifeHistory` and `Data@Exploitation` when they are set; see
[`LifeHistoryObs()`](https://msetool.openmse.com/reference/LifeHistoryObs.md)
and
[`ExploitationObs()`](https://msetool.openmse.com/reference/ExploitationObs.md).

The `Landings`, `Discards`, `CPUE`, `Survey`, and composition slots also
accept a list of objects named by the complex name and/or stock names,
matching stock-specific data in `OM@Data` (see
[data](https://msetool.openmse.com/reference/data-class.md)). With real
data, the observation model of each element is conditioned on that
element. Without real data, a list named by stock generates
stock-specific data and a single object generates data for all stocks
combined.

Direct construction via
[`methods::new()`](https://rdrr.io/r/methods/new.html) is not
recommended; use [`Obs()`](https://msetool.openmse.com/reference/Obs.md)
instead, which initialises all sub-objects automatically.

## Slots

- `Name`:

  `character` or `NULL`. Unique identifier for this observation model.
  See [`Obs()`](https://msetool.openmse.com/reference/Obs.md).

- `LifeHistory`:

  A
  [lifehistoryobs](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
  object. Observation error on life-history parameters (growth,
  maturity, natural mortality, etc.). See
  [`LifeHistoryObs()`](https://msetool.openmse.com/reference/LifeHistoryObs.md).

- `Exploitation`:

  An
  [exploitationobs](https://msetool.openmse.com/reference/exploitationobs-class.md)
  object. Observation error on exploitation processes (selectivity,
  retention, discard mortality). See
  [`ExploitationObs()`](https://msetool.openmse.com/reference/ExploitationObs.md).

- `Effort`:

  An
  [effortobs](https://msetool.openmse.com/reference/effortobs-class.md)
  object. Observation error on fishing effort. See
  [`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md).

- `Landings`:

  A [catchobs](https://msetool.openmse.com/reference/catchobs-class.md)
  object. Observation error on landed catch. See
  [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md).

- `Discards`:

  A [catchobs](https://msetool.openmse.com/reference/catchobs-class.md)
  object. Observation error on discarded catch. See
  [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md).

- `CPUE`:

  An
  [indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
  object. Observation error on catch-per-unit-effort indices. See
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).

- `Survey`:

  An
  [indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
  object. Observation error on fishery-independent survey indices. See
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).

- `LandingsAtAge`:

  A [compobs](https://msetool.openmse.com/reference/compobs-class.md)
  object. Observation error on landed catch-at-age composition. See
  [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md).

- `DiscardsAtAge`:

  A [compobs](https://msetool.openmse.com/reference/compobs-class.md)
  object. Observation error on discarded catch-at-age composition. See
  [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md).

- `LandingsAtSize`:

  A [compobs](https://msetool.openmse.com/reference/compobs-class.md)
  object. Observation error on landed catch-at-length composition. See
  [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md).

- `DiscardsAtSize`:

  A [compobs](https://msetool.openmse.com/reference/compobs-class.md)
  object. Observation error on discarded catch-at-length composition.
  See [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md).

- `SurveyAtAge`:

  A [compobs](https://msetool.openmse.com/reference/compobs-class.md)
  object. Observation error on survey age composition. Used in the `obs`
  object of a survey. See
  [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md).

- `SurveyAtSize`:

  A [compobs](https://msetool.openmse.com/reference/compobs-class.md)
  object. Observation error on survey length composition. Used in the
  `obs` object of a survey. See
  [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md).

- `Misc`:

  `list`. Miscellaneous additional objects.

## See also

- [`Obs()`](https://msetool.openmse.com/reference/Obs.md) for the
  constructor and accessor.

- [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md),
  [`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md),
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md),
  [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md) for
  sub-object constructors.

- [`LifeHistoryObs()`](https://msetool.openmse.com/reference/LifeHistoryObs.md),
  [`ExploitationObs()`](https://msetool.openmse.com/reference/ExploitationObs.md)
  for the life history and exploitation sub-objects.

- [data](https://msetool.openmse.com/reference/data-class.md) and
  [`Data()`](https://msetool.openmse.com/reference/Data.md) for the
  complementary observed-values object.

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  operating model constructor.

- [`ConvertObs()`](https://msetool.openmse.com/reference/ConvertObs.md)
  for converting legacy
  [Obs-legacy](https://msetool.openmse.com/reference/Obs-legacy-class.md)
  objects.

openMSE Technical Manual: [The Operating Model: Classes and
Components](https://docs.openmse.com/overview-objects.html), [Fishery
Data and Observations](https://docs.openmse.com/tech-observations.html)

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
[`indicesobs-class`](https://msetool.openmse.com/reference/indicesobs-class.md),
[`lifehistoryobs-class`](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
