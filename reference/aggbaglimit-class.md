# The `aggbaglimit` S4 Class

The `aggbaglimit` class declares an aggregate bag limit pooling catch
across several independently-modelled stocks for a single fleet -
management advice that does not belong to any one stock's
[advice](https://msetool.openmse.com/reference/advice-class.md) object.
Returned by `mmp`-class management procedures alongside a per-stock
`Advice` list. See
[`AggregateBagLimit()`](https://msetool.openmse.com/reference/AggregateBagLimit.md)
for the constructor and full parameter documentation.

## Slots

- `Fleet`:

  Character or numeric, length 1. Identifies the fleet the aggregate
  limit applies to, by name or position.

- `Stocks`:

  Character or numeric, length 2 or more. Identifies the stocks pooled
  under this limit, by name or position.

- `BagLimit`:

  Numeric, length 1. The aggregate limit, in fish per trip.

- `LimitType`:

  Character. `"boat"` or `"angler"` - see
  [`Advice()`](https://msetool.openmse.com/reference/Advice.md) for the
  shared definition. Governs enforcement for the aggregate limit and for
  any per-stock `BagLimit` set (as a species-specific sub-cap) on a
  stock included in `Stocks`.

- `ClosureMode`:

  Character. `"discard"` or `"stop"` - see
  [`Advice()`](https://msetool.openmse.com/reference/Advice.md) for the
  shared definition. Governs enforcement for the aggregate limit. Fish
  beyond a per-stock `BagLimit` sub-cap on a stock included in `Stocks`
  are always released.

- `Misc`:

  Miscellaneous list.

## See also

[`AggregateBagLimit()`](https://msetool.openmse.com/reference/AggregateBagLimit.md),
[advice](https://msetool.openmse.com/reference/advice-class.md)

openMSE Technical Manual: [Bag-Limit
Regulations](https://docs.openmse.com/tech-advice-implementation.html#sec-tech-advice-baglimit)
