# The `discardmortality` S4 Class

Defines the proportion of discarded catch that dies, at age or at
length, for use in a
[fleet](https://msetool.openmse.com/reference/fleet-class.md) object.
Discard mortality is optional; if not specified, all discarded fish are
assumed to survive. Objects are typically created via the
[`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)
constructor, which documents all parameters in detail.

## Slots

- `MeanAtAge`:

  `numeric` array or `NULL`. Mean discard mortality-at-age
  (`Sim x Age x Year x Area`). Values between 0 (all discards survive)
  and 1 (all discards die). See
  [`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md).

- `MeanAtLength`:

  `numeric` array or `NULL`. Mean discard mortality-at-length
  (`Sim x Length x Year x Area`). Values are evaluated at the midpoint
  of each bin (halfway between consecutive lower bounds); the `Class`
  dimension is labelled by bin lower bounds (see `Classes`). See
  [`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md).

- `Classes`:

  `numeric` or `NULL`. Lower bounds of length bins corresponding to the
  second dimension of `MeanAtLength`. Bin `k` spans
  `[Classes[k], Classes[k+1])`; the final bin is open-ended. Values in
  `MeanAtLength` are evaluated at bin midpoints, not at these lower
  bounds.

- `Misc`:

  `list`. Miscellaneous additional inputs. Used internally.

## See also

- [`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)
  for the constructor and full parameter documentation.

- [fleet](https://msetool.openmse.com/reference/fleet-class.md) for the
  enclosing fleet object.

- [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md),
  [`Retention()`](https://msetool.openmse.com/reference/Retention.md)
  for related fleet components.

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
[`effort-class`](https://msetool.openmse.com/reference/effort-class.md),
[`fleet-class`](https://msetool.openmse.com/reference/fleet-class.md),
[`retention-class`](https://msetool.openmse.com/reference/retention-class.md),
[`selectivity-class`](https://msetool.openmse.com/reference/selectivity-class.md)
