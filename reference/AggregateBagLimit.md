# Aggregate Bag Limit Constructor

Construct an
[aggbaglimit](https://msetool.openmse.com/reference/aggbaglimit-class.md)
object declaring an aggregate bag limit that pools catch across several
independently-modelled stocks for a single fleet - management advice
that does not belong to any one stock's
[`Advice()`](https://msetool.openmse.com/reference/Advice.md) object.
Used by `mmp`-class management procedures, which return a list of these
objects alongside the ordinary per-stock `Advice` list.

## Usage

``` r
AggregateBagLimit(
  Fleet,
  Stocks,
  BagLimit,
  LimitType = "boat",
  ClosureMode = "discard",
  Misc = list()
)
```

## Arguments

- Fleet:

  Character or numeric, length 1. The fleet the aggregate limit applies
  to, by name or position.

- Stocks:

  Character or numeric, length 2 or more. The stocks pooled under this
  limit, by name or position. A limit on a single stock does not need
  `AggregateBagLimit()` - set `BagLimit` directly on that stock's
  `Advice` object instead (see
  [`Advice()`](https://msetool.openmse.com/reference/Advice.md)).

- BagLimit:

  Numeric, length 1. The aggregate limit, in fish per trip (per angler
  if `LimitType = "angler"`, per vessel if `"boat"`).

- LimitType:

  Character. `"boat"` (default) or `"angler"` - see
  [`Advice()`](https://msetool.openmse.com/reference/Advice.md) for the
  shared definition. Also governs enforcement of any per-stock
  `BagLimit` set as a species-specific sub-cap on a stock included in
  `Stocks` (that stock's own `LimitType` is ignored).

- ClosureMode:

  Character. `"discard"` (default) or `"stop"` - see
  [`Advice()`](https://msetool.openmse.com/reference/Advice.md) for the
  shared definition. Governs enforcement of the aggregate limit: with
  `"stop"`, fishing on a trip ends once the pooled bag is reached. Fish
  beyond a per-stock `BagLimit` sub-cap on a stock included in `Stocks`
  are always released, since anglers keep fishing for the other stocks;
  that stock's own `ClosureMode` is ignored.

- Misc:

  Miscellaneous list. Default
  [`list()`](https://rdrr.io/r/base/list.html).

## Value

An
[aggbaglimit](https://msetool.openmse.com/reference/aggbaglimit-class.md)
object.

## Details

`AggregateBagLimit()` declares the one piece of a pooled bag-limit
regulation that cannot be expressed on any single stock's `Advice`
object: which stocks are pooled, and the ceiling that applies to their
combined catch. Everything else reuses the ordinary `Advice` mechanism:

- A species-specific sub-cap for one stock within the group is just an
  ordinary per-stock `BagLimit`, set on that stock's own `Advice` object
  (see [`Advice()`](https://msetool.openmse.com/reference/Advice.md)).
  No separate slot or argument is needed for this.

- `Theta`, `TripsScalar`, and `AnglerPerTrip` are read directly from the
  fleet's `Effort` object for the *first* stock listed in `Stocks`
  (`Fleet(OM)[[Stocks[1]]][[Fleet]]@Effort`) - not set here. This
  assumes the fleet's trip behaviour is consistent across the stocks it
  is pooled over, since these describe fleet activity rather than any
  one species.

`mmp`-class management procedures return a list of `AggregateBagLimit()`
objects (one per pooled regulation) alongside the ordinary per-stock
`Advice` list.

## See also

[aggbaglimit](https://msetool.openmse.com/reference/aggbaglimit-class.md)
for the class definition.
[`Advice()`](https://msetool.openmse.com/reference/Advice.md) for the
per-stock advice object aggregate bag limits complement.

openMSE Technical Manual: [The Advice
Object](https://docs.openmse.com/mp-advice-object.html), [Bag-Limit
Regulations](https://docs.openmse.com/tech-advice-implementation.html#sec-tech-advice-baglimit)
