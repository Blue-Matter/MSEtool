# `mse` Class

The `mse` class stores the complete results of a Management Strategy
Evaluation. It extends
[timeseries](https://msetool.openmse.com/reference/timeseries-class.md)
with the operating model, management procedures, unfished reference
states, biological reference points, and the historical time-series used
to initialize the projections.

## Details

The `mse` class inherits all time-series slots from
[timeseries](https://msetool.openmse.com/reference/timeseries-class.md),
covering the projection period. See
[timeseries](https://msetool.openmse.com/reference/timeseries-class.md)
for full slot descriptions including `Number`, `Biomass`, `Landings`,
`Discards`, `Effort`, and fishing mortality arrays.

## Slots

- `OM`:

  The [om](https://msetool.openmse.com/reference/om-class.md) object
  used as the operating model.

- `MPs`:

  Named list of management procedures evaluated in the MSE. Each element
  corresponds to one MP applied across all simulations.

- `Unfished`:

  An [unfished](https://msetool.openmse.com/reference/unfished-class.md)
  object containing unfished equilibrium and dynamic reference
  trajectories. See
  [unfished](https://msetool.openmse.com/reference/unfished-class.md)
  for details.

- `Reference`:

  A
  [reference](https://msetool.openmse.com/reference/reference-class.md)
  object containing biological and management reference points derived
  from the historical period. See
  [reference](https://msetool.openmse.com/reference/reference-class.md)
  for details.

- `Hist`:

  A
  [timeseries](https://msetool.openmse.com/reference/timeseries-class.md)
  object containing the historical time-series of population and fishery
  dynamics used to initialize the MSE projections. Use
  [`Hist()`](https://msetool.openmse.com/reference/Hist.md) to recover
  the complete
  [hist](https://msetool.openmse.com/reference/hist-class.md) object,
  e.g. to pass to
  [`Project()`](https://msetool.openmse.com/reference/Project.md) with
  additional management procedures.

- `PPD`:

  Nested named list of the data passed to the MPs (posterior predicted
  data): by MP, then simulation, then stock complex, each a
  [data](https://msetool.openmse.com/reference/data-class.md) object.
  The historical years are stored for the first MP only; use
  [`PPD()`](https://msetool.openmse.com/reference/PPD.md) to extract
  complete data objects for every MP.

- `Log`:

  `list`. Internal named list storing diagnostics, warnings, and
  assumptions recorded during processing. See
  [`Log()`](https://msetool.openmse.com/reference/Log.md). Not intended
  for direct user access.

- `Misc`:

  Named list for carrying arbitrary additional objects alongside the MSE
  results.

## See also

[hist](https://msetool.openmse.com/reference/hist-class.md),
[timeseries](https://msetool.openmse.com/reference/timeseries-class.md),
[om](https://msetool.openmse.com/reference/om-class.md),
[unfished](https://msetool.openmse.com/reference/unfished-class.md),
[reference](https://msetool.openmse.com/reference/reference-class.md),
[`Hist()`](https://msetool.openmse.com/reference/Hist.md),
[`Advice()`](https://msetool.openmse.com/reference/Advice.md)

openMSE Technical Manual: [An Example
MSE](https://docs.openmse.com/start-example-mse.html)
