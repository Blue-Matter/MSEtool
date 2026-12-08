# Extract Where the Fishing Mortality Cap Reduced Fishing

Reports, for every simulation, time step, and fleet where the cap on
fishing mortality (`OM@maxF`) reduced fishing in the projection, the
fraction of the fleet's effort that was fished.

## Usage

``` r
MaxFEffect(MSE)
```

## Arguments

- MSE:

  An [mse](https://msetool.openmse.com/reference/mse-class.md) object.

## Value

A data frame with one row per simulation, MP, time step, and fleet where
the cap reduced fishing:

- `Sim`: simulation index.

- `MP`: management procedure name.

- `Year`: calendar year (or decimal date for sub-annual time steps).

- `Fleet`: fleet name.

- `EffortFraction`: the fleet's effort as a fraction of the effort it
  would have fished without the cap.

## Details

`OM@maxF` caps the total apical fishing mortality of all fleets within
each area. Where the effort of the fleets (from effort advice, status
quo effort, or the effort found to catch a TAC) would exceed it, the
fishing mortality of every fleet fishing in that area is scaled down so
the total equals `OM@maxF`, and the fleet's effort in the projection
(`Effort(MSE)`) is the effort that gives the reduced fishing mortality.
Catches are reduced accordingly. A warning in the MSE log (`Log(MSE)`)
reports how often this happened for each MP.

## See also

[`TACAttainment()`](https://msetool.openmse.com/reference/TACAttainment.md),
[`EffortAttainment()`](https://msetool.openmse.com/reference/EffortAttainment.md),
[`BagLimitEffect()`](https://msetool.openmse.com/reference/BagLimitEffect.md)
