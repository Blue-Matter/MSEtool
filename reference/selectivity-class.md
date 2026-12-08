# The `selectivity` S4 Class

Defines selectivity-at-age, selectivity-at-length, or
selectivity-at-weight for use in a
[fleet](https://msetool.openmse.com/reference/fleet-class.md) object.
Selectivity is required for all fleets. Objects are typically created
via the
[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md)
constructor, which documents all parameters in detail.

## Slots

- `Pars`:

  `list`. Named list of selectivity parameters passed to `Model`. See
  [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md)
  and
  [`SelectivityModels()`](https://msetool.openmse.com/reference/Selectivity-Models.md).

- `Model`:

  `function` or `character` or `NULL`. Selectivity model identifier or
  function. See
  [`SelectivityModels()`](https://msetool.openmse.com/reference/Selectivity-Models.md).

- `isRel`:

  `logical`, `numeric`, or `character`. Whether length-based parameters
  are expressed relative to maturity `L50`. See
  [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md).

- `MeanAtAge`:

  `numeric` array or `NULL`. Mean selectivity-at-age
  (`Sim x Age x Year x Area`). See
  [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md).

- `MeanAtLength`:

  `numeric` array or `NULL`. Mean selectivity-at-length
  (`Sim x Length x Year x Area`). Values are evaluated at the midpoint
  of each bin (halfway between consecutive lower bounds); the `Class`
  dimension is labelled by bin lower bounds (see `Classes`). See
  [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md).

- `MeanAtWeight`:

  `numeric` array or `NULL`. Mean selectivity-at-weight
  (`Sim x Weight x Year x Area`). Values are evaluated at the midpoint
  of each bin; the `Class` dimension is labelled by bin lower bounds
  (see `Classes`). See
  [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md).

- `Classes`:

  `numeric` or `NULL`. Lower bounds of length or weight bins
  corresponding to the second dimension of `MeanAtLength` or
  `MeanAtWeight`. Bin `k` spans `[Classes[k], Classes[k+1])`; the final
  bin is open-ended. Values in `MeanAtLength`/`MeanAtWeight` are
  evaluated at bin midpoints, not at these lower bounds.

- `isAtLength`:

  `logical`. Whether `MeanAtLength`/`MeanAtWeight` reflect a genuinely
  length- (or weight-) selectivity schedule, as opposed to one derived
  from an age-only schedule (e.g. via the age-length key). Controls
  whether fleet weight-at-age calculations
  (`WeightFleetRetained`/`WeightFleetSelected`) weight by this object's
  at-length schedule or fall back to the stock's plain weight-at-age.
  Default `TRUE`.

- `Misc`:

  `list`. Miscellaneous additional inputs. Used internally.

## See also

- [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md)
  for the constructor and full parameter documentation.

- [`SelectivityModels()`](https://msetool.openmse.com/reference/Selectivity-Models.md)
  for available model functions.

- [fleet](https://msetool.openmse.com/reference/fleet-class.md) for the
  enclosing fleet object.

Other fleet:
[`Bioeconomic()`](https://msetool.openmse.com/reference/Bioeconomic.md),
[`Catchability()`](https://msetool.openmse.com/reference/Catchability.md),
[`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md),
[`Effort()`](https://msetool.openmse.com/reference/Effort.md),
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md),
[`Retention()`](https://msetool.openmse.com/reference/Retention.md),
[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md),
[`bioeconomic-class`](https://msetool.openmse.com/reference/bioeconomic-class.md),
[`catchability-class`](https://msetool.openmse.com/reference/catchability-class.md),
[`discardmortality-class`](https://msetool.openmse.com/reference/discardmortality-class.md),
[`effort-class`](https://msetool.openmse.com/reference/effort-class.md),
[`fleet-class`](https://msetool.openmse.com/reference/fleet-class.md),
[`retention-class`](https://msetool.openmse.com/reference/retention-class.md)
