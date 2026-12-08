# The `lifehistoryobs` S4 Class

Defines the observation error of the life history of a stock (growth,
weight, natural mortality, maturity, fecundity, stock-recruit
relationship and depletion). Used in the `LifeHistory` slot of an
[obs](https://msetool.openmse.com/reference/obs-class.md) object.
Objects are created via
[`LifeHistoryObs()`](https://msetool.openmse.com/reference/LifeHistoryObs.md),
which documents the specification of each component.

## Details

A component with a specification is observed and stored in
`Data@LifeHistory`; a component with an empty list is not. After
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)
conditions on real data, the `Stock` element of a component holds the
`Bias` and `CV` of each stock. See
[`LifeHistoryObs()`](https://msetool.openmse.com/reference/LifeHistoryObs.md).

## Slots

- `Ages`:

  `list`. Not used.

- `Length`:

  `list`. Observation error of growth: `list(Bias = , CV = )`.

- `Weight`:

  `list`. Observation error of weight.

- `NaturalMortality`:

  `list`. Observation error of natural mortality.

- `Maturity`:

  `list`. Observation error of maturity.

- `Fecundity`:

  `list`. Observation error of fecundity.

- `SRR`:

  `list`. Observation error of the stock-recruit relationship.

- `Spatial`:

  `list`. Not used.

- `Depletion`:

  `list`. Observation error of the final depletion.

- `Misc`:

  `list`. Miscellaneous additional objects.

## See also

- [`LifeHistoryObs()`](https://msetool.openmse.com/reference/LifeHistoryObs.md)
  for the constructor.

- [obs](https://msetool.openmse.com/reference/obs-class.md) for the
  enclosing object.

- [lifehistorydata](https://msetool.openmse.com/reference/lifehistorydata-class.md)
  for the observed values.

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
[`obs-class`](https://msetool.openmse.com/reference/obs-class.md)
