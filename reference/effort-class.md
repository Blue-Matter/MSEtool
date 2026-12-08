# The `effort` S4 Class

Defines historical fishing effort and associated spatial structure for
use in a [fleet](https://msetool.openmse.com/reference/fleet-class.md)
object. Objects are typically created via the
[`Effort()`](https://msetool.openmse.com/reference/Effort.md)
constructor, which documents all parameters in detail.

## Slots

- `Effort`:

  `numeric` array, data frame, or `NULL`. Historical fishing effort. See
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md) for
  accepted formats.

- `Units`:

  `character` or `NULL`. Units of fishing effort (e.g., `"hours"`,
  `"trips"`). When `Units = "trips"` the effort array is already on the
  absolute trips scale and
  [`TripsScalar()`](https://msetool.openmse.com/reference/Effort.md) is
  ignored by bag-limit management procedures. See
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md).

- `Distribution`:

  `numeric` array or `NULL`. Fraction of total effort allocated to each
  spatial area (`Sim x Year x Area`). See
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md).

- `Targeting`:

  `numeric` array or `NULL`. Spatial targeting exponent (`Sim x Year`).
  See [`Effort()`](https://msetool.openmse.com/reference/Effort.md).

- `ReleaseValue`:

  `numeric` array or `NULL`. Value of released catch relative to
  retained catch in the spatial effort utility (`Sim x Year`). See
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md).

- `Maximum`:

  `numeric` array or `NULL`. Maximum allowable effort in projections
  (`Sim x Year`). See
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md).

- `Mode`:

  `character` or `NULL`. How effort in an area becomes fishing
  mortality: `"Density"` (default), in proportion to effort per unit
  area, or `"Biomass"`, in proportion to the effort share in the area
  regardless of its size. See
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md).

- `TripsScalar`:

  `numeric` array or `NULL`. Time-varying scalar \\\alpha_f(t)\\
  converting the effort index to absolute angler trip counts via
  \\T_f(t) = \alpha_f(t) \cdot E_f(t)\\ (`Sim x Year`). The `Year`
  dimension may be length 1 (replicated internally) or span the full
  model time series. Required by bag-limit management procedures when
  `Units != "trips"`. Ignored when `Units = "trips"`. See
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md).

- `AnglerPerTrip`:

  `numeric` array or `NULL`. Mean number of anglers per trip
  (`Sim x Year`). Used by bag-limit management procedures to convert a
  per-angler bag limit to a fleet-level retention cap via
  \\C^{\text{bag}}\_f(t) = B_f \cdot A_f(t) \cdot T_f(t)\\, where
  \\B_f\\ is the bag limit (fish per angler per trip) and \\T_f(t)\\ is
  the number of trips. See
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md).

- `Theta`:

  `numeric` array or `NULL`. Overdispersion parameter \\\theta\\ of the
  negative binomial within-trip catch distribution (`Sim x Year`). The
  `Year` dimension may be length 1 (replicated internally) or span the
  full model time series. Used by bag-limit management procedures to
  model the distribution of retained catch across trips at a given mean
  catch rate. See
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md).

- `StockTargetingLambda`:

  `numeric` array or `NULL`. Multiplier on this fleet's resistance to
  changing its stock-targeting mix (`Sim x Year`). Multi-stock TAC
  solving only. `1` (default) leaves the internally derived value
  unchanged; `0` removes the resistance; larger values make the fleet
  hold its existing mix more strongly. See
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md).

- `Misc`:

  `list`. Miscellaneous additional inputs.

## See also

[`Effort()`](https://msetool.openmse.com/reference/Effort.md) for the
constructor and full parameter documentation.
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
[`bioeconomic-class`](https://msetool.openmse.com/reference/bioeconomic-class.md),
[`catchability-class`](https://msetool.openmse.com/reference/catchability-class.md),
[`discardmortality-class`](https://msetool.openmse.com/reference/discardmortality-class.md),
[`fleet-class`](https://msetool.openmse.com/reference/fleet-class.md),
[`retention-class`](https://msetool.openmse.com/reference/retention-class.md),
[`selectivity-class`](https://msetool.openmse.com/reference/selectivity-class.md)
