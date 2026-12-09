# `hist` Class

The `hist` class stores the complete historical time-series generated
from an [om](https://msetool.openmse.com/reference/om-class.md) object.
It extends the
[timeseries](https://msetool.openmse.com/reference/timeseries-class.md)
with the originating operating model, unfished reference states,
biological reference points, and associated observational data. Objects
of this class are typically created by running
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md), and
serve as the starting point for forward projections in the MSE.

## Slots

- `OM`:

  The [om](https://msetool.openmse.com/reference/om-class.md) object
  used to generate the historical time-series.

- `Unfished`:

  An [unfished](https://msetool.openmse.com/reference/unfished-class.md)
  object containing two
  [popdynamics](https://msetool.openmse.com/reference/popdynamics-class.md)
  sub-objects:

  - `Equilibrium`: Unfished equilibrium population dynamics, used as the
    baseline for computing biological reference points such as B0 and
    SSB0.

  - `Dynamic`: Unfished dynamic population trajectories, representing
    the counterfactual population in the absence of fishing over the
    historical period.

- `Reference`:

  A
  [reference](https://msetool.openmse.com/reference/reference-class.md)
  object containing biological and management reference points.

- `Data`:

  A nested named list of
  [data](https://msetool.openmse.com/reference/data-class.md) objects
  containing historical observations generated during the spool-up
  phase. The list has two levels:

  - **Level 1** (`nSim` elements, or length 1 if all simulations are
    identical): one entry per simulation.

  - **Level 2** (one entry per stock complex defined in the
    [om](https://msetool.openmse.com/reference/om-class.md)): a
    [data](https://msetool.openmse.com/reference/data-class.md) object
    holding the observations for that complex.

- `Log`:

  `list`. Internal named list storing diagnostics, warnings, and
  assumptions recorded during processing. See
  [`Log()`](https://msetool.openmse.com/reference/Log.md). Not intended
  for direct user access.

- `Misc`:

  Named list for carrying arbitrary additional objects alongside the
  historical results. Useful for attaching model-specific diagnostics or
  intermediate outputs.

- `Number`:

  List of numbers-at-age arrays, one element per stock. Each array has
  dimensions `Sim × Age × Year × Area`.

- `Biomass`:

  Total biomass array with dimensions `Sim × Stock × Year`.

- `SBiomass`:

  Spawning biomass array with dimensions `Sim × Stock × Year`.

- `SProduction`:

  Spawning production array with dimensions `Sim × Stock × Year`.

- `Interactions`:

  Total biomass interacting with fishing gear, by stock and fleet. Array
  with dimensions `Sim × Stock × Year × Fleet`.

- `Landings`:

  Total landed biomass by stock and fleet. Array with dimensions
  `Sim × Stock × Year × Fleet`.

- `Discards`:

  Total dead discards (biomass) by stock and fleet. Fish released alive
  are not included. Array with dimensions `Sim × Stock × Year × Fleet`.

- `InteractAtAge`:

  List of interactions-at-age arrays (numbers), one element per stock.
  Each array has dimensions `Sim × Age × Year × Fleet × Area`.

- `LandingsAtAge`:

  List of landings-at-age arrays (numbers), one element per stock. Each
  array has dimensions `Sim × Age × Year × Fleet × Area`.

- `DiscardsAtAge`:

  List of dead discards-at-age arrays (numbers), one element per stock.
  Each array has dimensions `Sim × Age × Year × Fleet × Area`.

- `LandingsAtSize`:

  Nested list of landings-at-size arrays (numbers), indexed by stock
  then fleet. Each array has dimensions `Sim × Class × Year × Area`.

- `DiscardsAtSize`:

  Nested list of dead discards-at-size arrays (numbers), indexed by
  stock then fleet. Each array has dimensions
  `Sim × Class × Year × Area`.

- `Effort`:

  Fishing effort array with dimensions `Sim × Year × Fleet`.

- `Distribution`:

  Fleet effort distribution across areas. Array with dimensions
  `Sim × Year × Fleet × Area`.

- `FInteract`:

  Apical fishing mortality for fish that interact with the fishing gear.
  Array with dimensions `Sim × Stock × Year × Fleet` (`array.null`).

- `FDead`:

  Apical fishing mortality for fish killed by the fishing gear. Array
  with dimensions `Sim × Stock × Year × Fleet` (`array.null`).

- `FRetain`:

  Apical fishing mortality for fish retained by fishers. Array with
  dimensions `Sim × Stock × Year × Fleet` (`array.null`).

- `FInteractArea`:

  Area- and age-specific fishing mortality for fish interacting with the
  gear, as a list by stock. Each element has dimensions
  `Sim × Age × Year × Fleet × Area` (`array.list.null`).

- `FDeadArea`:

  Area- and age-specific fishing mortality for fish killed by the gear,
  as a list by stock. Each element has dimensions
  `Sim × Age × Year × Fleet × Area` (`array.list.null`).

- `FRetainArea`:

  Area- and age-specific fishing mortality for retained fish, as a list
  by stock. Each element has dimensions
  `Sim × Age × Year × Fleet × Area` (`array.list.null`).

## See also

[om](https://msetool.openmse.com/reference/om-class.md),
[unfished](https://msetool.openmse.com/reference/unfished-class.md),
[reference](https://msetool.openmse.com/reference/reference-class.md),
[timeseries](https://msetool.openmse.com/reference/timeseries-class.md),
[data](https://msetool.openmse.com/reference/data-class.md),
[popdynamics](https://msetool.openmse.com/reference/popdynamics-class.md)

openMSE Technical Manual: [An Example
MSE](https://docs.openmse.com/start-example-mse.html)
