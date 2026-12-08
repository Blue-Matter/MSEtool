# The `retention` S4 Class

Defines retention-at-age, retention-at-length, or retention-at-weight
for use in a
[fleet](https://msetool.openmse.com/reference/fleet-class.md) object.
Retention is optional; if not specified, all age and length classes are
assumed fully retained. Objects are typically created via the
[`Retention()`](https://msetool.openmse.com/reference/Retention.md)
constructor, which documents all parameters in detail.

## Slots

- `Pars`:

  `list`. Named list of retention parameters passed to `Model`. See
  [`Retention()`](https://msetool.openmse.com/reference/Retention.md)
  and
  [`RetentionModels()`](https://msetool.openmse.com/reference/Retention-Models.md).

- `Model`:

  `function` or `character` or `NULL`. Retention model identifier or
  function. See
  [`RetentionModels()`](https://msetool.openmse.com/reference/Retention-Models.md).

- `isRel`:

  `logical`, `numeric`, or `character`. Whether length-based parameters
  are expressed relative to maturity `L50`. See
  [`Retention()`](https://msetool.openmse.com/reference/Retention.md).

- `MeanAtAge`:

  `numeric` array or `NULL`. Mean retention-at-age
  (`Sim x Age x Year x Area`). See
  [`Retention()`](https://msetool.openmse.com/reference/Retention.md).

- `MeanAtLength`:

  `numeric` array or `NULL`. Mean retention-at-length
  (`Sim x Length x Year x Area`). Values are evaluated at the midpoint
  of each bin (halfway between consecutive lower bounds); the `Class`
  dimension is labelled by bin lower bounds (see `Classes`). See
  [`Retention()`](https://msetool.openmse.com/reference/Retention.md).

- `MeanAtWeight`:

  `numeric` array or `NULL`. Mean retention-at-weight
  (`Sim x Weight x Year x Area`). Values are evaluated at the midpoint
  of each bin; the `Class` dimension is labelled by bin lower bounds
  (see `Classes`). See
  [`Retention()`](https://msetool.openmse.com/reference/Retention.md).

- `Classes`:

  `numeric` or `NULL`. Lower bounds of length or weight bins
  corresponding to the second dimension of `MeanAtLength` or
  `MeanAtWeight`. Bin `k` spans `[Classes[k], Classes[k+1])`; the final
  bin is open-ended. Values in `MeanAtLength`/`MeanAtWeight` are
  evaluated at bin midpoints, not at these lower bounds.

- `isAtLength`:

  `logical`. Whether `MeanAtLength`/`MeanAtWeight` reflect a genuinely
  length- (or weight-) retention schedule. When `FALSE`, fleet retained
  weight-at-age (`WeightFleetRetained`) equals the selected
  weight-at-age (`WeightFleetSelected`). Set to `FALSE` when the object
  is populated from `MeanAtAge` or `MeanAtWeight` alone. Default `TRUE`.

- `Misc`:

  `list`. Miscellaneous additional inputs. For internal use.

## See also

- [`Retention()`](https://msetool.openmse.com/reference/Retention.md)
  for the constructor and full parameter documentation.

- [`RetentionModels()`](https://msetool.openmse.com/reference/Retention-Models.md)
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
[`selectivity-class`](https://msetool.openmse.com/reference/selectivity-class.md)
