# The `fleet` S4 Class

Defines the fishing characteristics of a fleet for use in an operating
model. Objects are typically created via the
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) constructor,
which documents all parameters in detail.

## Slots

- `Name`:

  `character` or `NULL`. Unique fleet identifier.

- `Effort`:

  An [effort](https://msetool.openmse.com/reference/effort-class.md)
  object defining historical fishing effort, spatial distribution, and
  targeting behaviour. See
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md).

- `Catchability`:

  A
  [catchability](https://msetool.openmse.com/reference/catchability-class.md)
  object defining gear efficiency and optional projected-year trends or
  stochasticity. See
  [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md).

- `Selectivity`:

  A
  [selectivity](https://msetool.openmse.com/reference/selectivity-class.md)
  object defining selectivity-at-age, -at-length, or -at-weight.
  Required for all fleets. See
  [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md).

- `Retention`:

  A
  [retention](https://msetool.openmse.com/reference/retention-class.md)
  object defining retention-at-age, -at-length, or -at-weight. Optional;
  defaults to full retention if not supplied. See
  [`Retention()`](https://msetool.openmse.com/reference/Retention.md).

- `DiscardMortality`:

  A
  [discardmortality](https://msetool.openmse.com/reference/discardmortality-class.md)
  object defining the proportion of discarded catch that dies. Optional;
  defaults to 0 (all discards survive) if not supplied. See
  [`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md).

- `Closure`:

  `numeric` array or `NULL`. Spatio-temporal closure schedule with
  dimensions `Sim x Year x Area`. Values of 1 indicate an open area; 0
  indicates a closed area. Defaults to 1 (all areas open) if not
  supplied. A closed stock is released in an area the fleet still fishes
  for other stocks. See
  [`Fleet()`](https://msetool.openmse.com/reference/Fleet.md).

- `WeightFleetRetained`:

  `numeric` array or `NULL`. Mean weight-at-age of fish *retained*
  (landed) by this fleet (`Sim x Age x Year`) – selectivity- and
  retention-weighted. Used to convert landed numbers-at-age to landed
  biomass. If `NA`, computed from selectivity, retention, and the
  stock's weight-at-length during
  [`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md).
  Exposed via the
  [`WeightFleetRetained()`](https://msetool.openmse.com/reference/Fleet.md)
  accessor. See
  [`Fleet()`](https://msetool.openmse.com/reference/Fleet.md).

- `WeightFleetSelected`:

  `numeric` array or `NULL`. Mean weight-at-age of fish *selected*
  (encountered/caught, before retention) by this fleet
  (`Sim x Age x Year`) – selectivity-weighted only, not
  retention-weighted. Combined with `WeightFleetRetained` to compute
  discards biomass as the residual between selected and retained
  biomass. If `NA`, computed from selectivity and the stock's
  weight-at-length during
  [`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md).
  See [`Fleet()`](https://msetool.openmse.com/reference/Fleet.md).

- `Bioeconomic`:

  A
  [bioeconomic](https://msetool.openmse.com/reference/bioeconomic-class.md)
  object. Not used in simulations.

- `Dynamics`:

  List. Not used. Default [`list()`](https://rdrr.io/r/base/list.html).

- `nYear`:

  `numeric` or `NULL`. Number of years. Inherited from the paired
  [stock](https://msetool.openmse.com/reference/stock-class.md) during
  [`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md).

- `pYear`:

  `numeric` or `NULL`. Number of projection years. Inherited from the
  paired [stock](https://msetool.openmse.com/reference/stock-class.md)
  during
  [`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md).

- `nSim`:

  `numeric` or `NULL`. Number of simulation replicates. Inherited from
  the paired
  [stock](https://msetool.openmse.com/reference/stock-class.md) during
  [`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md).

- `CurrentYear`:

  `numeric` or `NULL`. Current calendar year. Inherited from the paired
  [stock](https://msetool.openmse.com/reference/stock-class.md) during
  [`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md).

- `Years`:

  `numeric` or `NULL`. Full year vector (historical and projected).
  Inherited from the paired
  [stock](https://msetool.openmse.com/reference/stock-class.md) during
  [`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md).

- `Seasons`:

  `numeric` or `NULL`. Number of seasons. Inherited from the paired
  [stock](https://msetool.openmse.com/reference/stock-class.md) during
  [`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md).

- `Misc`:

  `list`. Miscellaneous additional inputs.

## See also

[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) for the
constructor and full parameter documentation.
[`Effort()`](https://msetool.openmse.com/reference/Effort.md),
[`Catchability()`](https://msetool.openmse.com/reference/Catchability.md),
[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md),
[`Retention()`](https://msetool.openmse.com/reference/Retention.md),
[`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)
for sub-object constructors.

openMSE Technical Manual: [The Operating Model: Classes and
Components](https://docs.openmse.com/overview-objects.html)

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
[`retention-class`](https://msetool.openmse.com/reference/retention-class.md),
[`selectivity-class`](https://msetool.openmse.com/reference/selectivity-class.md)
