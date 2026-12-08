# The `catchability` S4 Class

Defines gear or vessel efficiency for use in a
[fleet](https://msetool.openmse.com/reference/fleet-class.md) object.
Objects are typically created via the
[`Catchability()`](https://msetool.openmse.com/reference/Catchability.md)
constructor, which documents all parameters in detail.

## Slots

- `Efficiency`:

  `numeric`, array, or `NULL`. Gear efficiency (`q`). See
  [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md).

- `qCV`:

  `numeric` or `NULL`. Coefficient of variation for stochastic variation
  in catchability during projected years. See
  [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md).

- `qInc`:

  `numeric` or `NULL`. Annual percentage increase in catchability during
  projected years. See
  [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md).

- `Misc`:

  `list`. Miscellaneous additional inputs. Used internally.

## See also

- [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md)
  for the constructor and full parameter documentation.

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
[`discardmortality-class`](https://msetool.openmse.com/reference/discardmortality-class.md),
[`effort-class`](https://msetool.openmse.com/reference/effort-class.md),
[`fleet-class`](https://msetool.openmse.com/reference/fleet-class.md),
[`retention-class`](https://msetool.openmse.com/reference/retention-class.md),
[`selectivity-class`](https://msetool.openmse.com/reference/selectivity-class.md)
