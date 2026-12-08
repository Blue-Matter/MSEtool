# The `stock` S4 Class

Defines the biological and population-dynamics properties of a stock for
use in an operating model. Objects are typically created via
[`Stock()`](https://msetool.openmse.com/reference/Stock.md), which
documents all parameters in detail and initialises sub-objects
automatically.

## Details

This class is the central biological object in the operating model
framework. The bookkeeping slots `nYear`, `pYear`, `nSim`,
`CurrentYear`, and `Years` are populated with working defaults by
[`Stock()`](https://msetool.openmse.com/reference/Stock.md) and set from
the [`OM()`](https://msetool.openmse.com/reference/OM.md) by
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md); they
need not be set manually.

Direct construction via
[`methods::new()`](https://rdrr.io/r/methods/new.html) is not
recommended; use
[`Stock()`](https://msetool.openmse.com/reference/Stock.md) instead,
which validates inputs and initialises all sub-objects.

## Slots

- `Name`:

  `character`. Unique stock identifier.

- `CommonName`:

  `character`. Common name of the species.

- `Species`:

  `character`. Scientific name of the species.

- `Ages`:

  An [ages](https://msetool.openmse.com/reference/ages-class.md) object
  defining the age structure. See
  [`Ages()`](https://msetool.openmse.com/reference/Ages.md).

- `Length`:

  A [length](https://msetool.openmse.com/reference/length-class.md)
  object defining the length-at-age schedule. See
  [`Length()`](https://msetool.openmse.com/reference/Length.md).

- `Weight`:

  A [weight](https://msetool.openmse.com/reference/weight-class.md)
  object defining the weight-at-age and weight-at-length schedules. See
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md).

- `NaturalMortality`:

  A
  [naturalmortality](https://msetool.openmse.com/reference/naturalmortality-class.md)
  object defining the natural mortality schedule. See
  [`NaturalMortality()`](https://msetool.openmse.com/reference/NaturalMortality.md).

- `Maturity`:

  A [maturity](https://msetool.openmse.com/reference/maturity-class.md)
  object defining the maturity schedule. See
  [`Maturity()`](https://msetool.openmse.com/reference/Maturity.md).

- `Fecundity`:

  A
  [fecundity](https://msetool.openmse.com/reference/fecundity-class.md)
  object defining egg production as a function of age or length.
  Optional — when empty, spawning production (`SProduction`) equals
  spawning biomass (`SBiomass`). See
  [`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md).

- `SRR`:

  A [srr](https://msetool.openmse.com/reference/srr-class.md) object
  defining the stock-recruitment relationship and recruitment
  variability. See
  [`SRR()`](https://msetool.openmse.com/reference/SRR.md) and
  [`SRRModels()`](https://msetool.openmse.com/reference/SRRModels.md).

- `Spatial`:

  A [spatial](https://msetool.openmse.com/reference/spatial-class.md)
  object defining spatial structure and movement dynamics. Optional —
  when empty, a single well-mixed area is assumed. See
  [`Spatial()`](https://msetool.openmse.com/reference/Spatial.md).

- `Depletion`:

  A
  [depletion](https://msetool.openmse.com/reference/depletion-class.md)
  object defining depletion assumptions at the start (`Initial`) and/or
  end (`Final`) of the historical period. Optional — when empty, the
  stock starts unfished and terminal depletion is determined by the
  [`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) and
  [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md)
  parameters. See
  [`Depletion()`](https://msetool.openmse.com/reference/Depletion.md).

- `ProcessError`:

  A
  [processerror](https://msetool.openmse.com/reference/processerror-class.md)
  object defining process error in the numbers-at-age. Optional — when
  empty, the numbers-at-age have no process error. See
  [`ProcessError()`](https://msetool.openmse.com/reference/ProcessError.md).

- `nYear`:

  `numeric(1)`. Number of historical years. Initialised to `20` by
  [`Stock()`](https://msetool.openmse.com/reference/Stock.md) and set
  from the [`OM()`](https://msetool.openmse.com/reference/OM.md) by
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md).

- `pYear`:

  `numeric(1)`. Number of projection years. Initialised to `30` by
  [`Stock()`](https://msetool.openmse.com/reference/Stock.md) and set
  from the [`OM()`](https://msetool.openmse.com/reference/OM.md) by
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md).

- `nSim`:

  `numeric(1)`. Number of stochastic simulations. Initialised to `48` by
  [`Stock()`](https://msetool.openmse.com/reference/Stock.md) and set
  from the [`OM()`](https://msetool.openmse.com/reference/OM.md) by
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md).

- `CurrentYear`:

  `numeric(1)`. Final calendar year of the historical period.
  Initialised to the current system year by
  [`Stock()`](https://msetool.openmse.com/reference/Stock.md) and set
  from the [`OM()`](https://msetool.openmse.com/reference/OM.md) by
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md).

- `Years`:

  `numeric`. Vector of all model years (historical + projection),
  derived from `nYear`, `pYear`, `CurrentYear`, and `Seasons`. Set from
  the [`OM()`](https://msetool.openmse.com/reference/OM.md) by
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md).

- `Seasons`:

  `numeric(1)`. Number of seasons per calendar year.

- `Misc`:

  `list`. Used internally.

- `Log`:

  `list`. Internal named list storing diagnostics, warnings, and
  assumptions recorded during processing. See
  [`Log()`](https://msetool.openmse.com/reference/Log.md). Not intended
  for direct user access.

## See also

- [`Stock()`](https://msetool.openmse.com/reference/Stock.md) for the
  constructor and accessor functions.

- [`Ages()`](https://msetool.openmse.com/reference/Ages.md),
  [`Length()`](https://msetool.openmse.com/reference/Length.md),
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md),
  [`NaturalMortality()`](https://msetool.openmse.com/reference/NaturalMortality.md),
  [`Maturity()`](https://msetool.openmse.com/reference/Maturity.md),
  [`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md),
  [`SRR()`](https://msetool.openmse.com/reference/SRR.md),
  [`Spatial()`](https://msetool.openmse.com/reference/Spatial.md),
  [`Depletion()`](https://msetool.openmse.com/reference/Depletion.md),
  [`ProcessError()`](https://msetool.openmse.com/reference/ProcessError.md)
  for the sub-object constructors.

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  operating model constructor.

- [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for how
  `Pars`, `Model`, and `MeanAt*` arrays are specified across
  sub-objects.

openMSE Technical Manual: [The Operating Model: Classes and
Components](https://docs.openmse.com/overview-objects.html)

Other stock: [`Stock()`](https://msetool.openmse.com/reference/Stock.md)
