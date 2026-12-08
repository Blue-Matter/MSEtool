# Extract the Effect of Bag Limits from an MSE Object

Reports, for every simulation, time step, fleet, and stock where a bag
limit applied in the projection, the number of trips and how the bag
limit reduced the catch kept on them.

## Usage

``` r
BagLimitEffect(MSE)
```

## Arguments

- MSE:

  An [mse](https://msetool.openmse.com/reference/mse-class.md) object.

## Value

A data frame with one row per simulation, MP, time step, fleet, and
stock where a bag limit applied to the fleet:

- `Sim`: simulation index.

- `MP`: management procedure name.

- `Year`: calendar year (or decimal date for sub-annual time steps).

- `Fleet`: fleet name.

- `Stock`: stock name.

- `Trips`: the fleet's number of trips.

- `TimeFraction`: fraction of each trip's fishing time used before the
  bag is reached (`1` without a stop-mode bag limit).

- `RetentionFraction`: fraction of the stock's retained catch kept, the
  rest released (`1` without a discard-mode bag limit on the stock).

## Details

A bag limit keeps a fraction \\\rho = E\[\min(X, B)\] / \mu\\ of the
catch per trip that would be kept without it (see
[`Advice()`](https://msetool.openmse.com/reference/Advice.md)). With
`ClosureMode = "discard"` this fraction is applied to retention
(`RetentionFraction`); with `ClosureMode = "stop"` it is applied to the
fishing time of each trip (`TimeFraction`), so the fleet's effort in the
projection (`Effort(MSE)`) is `TimeFraction` times the effort of its
trips. Observed effort data generated in the projection are based on
trips.

## See also

[`Advice()`](https://msetool.openmse.com/reference/Advice.md),
[`AggregateBagLimit()`](https://msetool.openmse.com/reference/AggregateBagLimit.md),
[`TACAttainment()`](https://msetool.openmse.com/reference/TACAttainment.md),
[`EffortAttainment()`](https://msetool.openmse.com/reference/EffortAttainment.md)

openMSE Technical Manual: [Bag-Limit
Regulations](https://docs.openmse.com/tech-advice-implementation.html#sec-tech-advice-baglimit)
