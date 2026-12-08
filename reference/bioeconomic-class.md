# The `bioeconomic` S4 Class

Stores revenue, cost, and investment dynamics for fleet-level or
stock-level bioeconomic analyses. Objects are typically created via the
[`Bioeconomic()`](https://msetool.openmse.com/reference/Bioeconomic.md)
constructor, which documents all parameters in detail.

## Details

**Note:** bioeconomic objects are not used in simulations.

## Slots

- `Revenue`:

  `numeric` array or `NULL`. Revenue by simulation, fleet, and year. See
  [`Bioeconomic()`](https://msetool.openmse.com/reference/Bioeconomic.md).

- `Cost`:

  `numeric` or `NULL`. Operating cost per unit of effort. See
  [`Bioeconomic()`](https://msetool.openmse.com/reference/Bioeconomic.md).

- `Investment`:

  `numeric` or `NULL`. Cost of adding a unit of effort. See
  [`Bioeconomic()`](https://msetool.openmse.com/reference/Bioeconomic.md).

- `Disinvestment`:

  `numeric` or `NULL`. Cost of removing a unit of effort. See
  [`Bioeconomic()`](https://msetool.openmse.com/reference/Bioeconomic.md).

- `Depreciation`:

  `numeric` or `NULL`. Depreciation rate of effort units. See
  [`Bioeconomic()`](https://msetool.openmse.com/reference/Bioeconomic.md).

- `Discount`:

  `numeric` or `NULL`. Discount factor applied to future values. See
  [`Bioeconomic()`](https://msetool.openmse.com/reference/Bioeconomic.md).

- `Misc`:

  `list`. Miscellaneous additional inputs.

## See also

[`Bioeconomic()`](https://msetool.openmse.com/reference/Bioeconomic.md)
for the constructor and full parameter documentation.
[fleet](https://msetool.openmse.com/reference/fleet-class.md) for the
enclosing fleet object.

Other fleet:
[`Bioeconomic()`](https://msetool.openmse.com/reference/Bioeconomic.md),
[`Catchability()`](https://msetool.openmse.com/reference/Catchability.md),
[`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md),
[`Effort()`](https://msetool.openmse.com/reference/Effort.md),
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md),
[`Retention()`](https://msetool.openmse.com/reference/Retention.md),
[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md),
[`catchability-class`](https://msetool.openmse.com/reference/catchability-class.md),
[`discardmortality-class`](https://msetool.openmse.com/reference/discardmortality-class.md),
[`effort-class`](https://msetool.openmse.com/reference/effort-class.md),
[`fleet-class`](https://msetool.openmse.com/reference/fleet-class.md),
[`retention-class`](https://msetool.openmse.com/reference/retention-class.md),
[`selectivity-class`](https://msetool.openmse.com/reference/selectivity-class.md)
