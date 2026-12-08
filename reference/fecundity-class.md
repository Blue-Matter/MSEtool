# The `fecundity` S4 Class

Defines the fecundity schedule for a
[stock](https://msetool.openmse.com/reference/stock-class.md) object,
expressed as reproductive output per individual as a function of age or
length. This object is optional — see *Default Behaviour* in
[`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md) for
what happens when it is omitted. Objects are typically created via
[`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md),
which documents all parameters, validates inputs, and infers the
fecundity model automatically when possible.

## Details

Direct construction via
[`methods::new()`](https://rdrr.io/r/methods/new.html) is not
recommended; use
[`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md)
instead, which handles model inference and object validation.

This object is optional. When empty,
[`Populate()`](https://msetool.openmse.com/reference/Populate.md)
computes spawning production (`SProduction`) as mature weight-at-age
(i.e. identical to spawning biomass, `SBiomass`). When populated,
`SProduction` is in the units of this object (e.g. eggs per individual),
allowing reproductive output to differ from biomass — relevant for
species where egg production is not proportional to weight.

## Slots

- `Pars`:

  `list`. Named list of fecundity model parameters whose names
  correspond to those expected by `Model`. See
  [`FecundityModels()`](https://msetool.openmse.com/reference/Fecundity-Models.md)
  for parameter sets and [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for
  accepted input formats.

- `Model`:

  `function` or `character(1)`. Fecundity model identifier, matched to
  one of
  [`FecundityModels()`](https://msetool.openmse.com/reference/Fecundity-Models.md).
  Set automatically from the parameter names when `Pars` is supplied
  without an explicit model.

- `Units`:

  `character(1)`. Unit of reproductive output (e.g., `"eggs"`).
  Determines the unit of the `SProduction` slot in
  [hist](https://msetool.openmse.com/reference/hist-class.md) objects.
  When this object is empty, `SProduction` defaults to spawning biomass
  and `Units` is irrelevant.

- `MeanAtAge`:

  `array`. Mean fecundity-at-age with named dimensions `Sim`, `Age`, and
  `Year`. Populated automatically by
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  `Pars` and `Model` are set; may also be supplied directly when `Pars`
  is empty. When `Pars` contains a matched model, any existing values
  are overwritten. See [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html).

- `MeanAtLength`:

  `array`. Mean fecundity-at-length with named dimensions `Sim`,
  `Class`, and `Year`. Populated automatically when an at-length
  fecundity model is used, or may be supplied directly. Values are
  evaluated at the midpoint of each bin (halfway between consecutive
  lower bounds); the `Class` dimension is labelled by bin lower bounds
  (see `Classes`). Converted to `MeanAtAge` via the `ALK` during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  `MeanAtAge` is not already populated. See [Specifying Biological and
  Fleet Schedules](https://docs.openmse.com/concept-schedules.html).

- `MeanAtWeight`:

  `array`. Mean fecundity at weight with named dimensions `Sim`,
  `Class`, and `Year`. Populated automatically when an at-weight
  fecundity model is used, or may be supplied directly. Values are
  evaluated at the midpoint of each bin; the `Class` dimension is
  labelled by bin lower bounds (see `Classes`). Converted to `MeanAtAge`
  via the `AWK` during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  `MeanAtAge` is not already populated. Requires a populated
  [weight](https://msetool.openmse.com/reference/weight-class.md) object
  with a non-`NULL` `CVatAge` slot (so that the `AWK` exists). See
  [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html).

- `Classes`:

  `numeric`. Age classes (in years) or lower bounds of length bins,
  corresponding to the `MeanAt*` array in use. For length bins, bin `k`
  spans `[Classes[k], Classes[k+1])`; the final bin is open-ended.
  Values in `MeanAtLength` are evaluated at bin midpoints, not at these
  lower bounds.

- `Timing`:

  `array` or `numeric`. Not used. Spawning time within the time step is
  set by `SRR@SpawnTimeFrac` (see
  [`SRR()`](https://msetool.openmse.com/reference/SRR.md)).

- `Misc`:

  `list`. Used internally.

## See also

- [`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md)
  for the constructor and accessor functions.

- [`FecundityModels()`](https://msetool.openmse.com/reference/Fecundity-Models.md)
  for available models and their required parameters.

- [`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md)
  for accepted unit strings.

- [`Populate()`](https://msetool.openmse.com/reference/Populate.md) for
  array population.

- [`Length()`](https://msetool.openmse.com/reference/Length.md) and
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md) for the
  companion schedules used in the default spawning biomass calculation
  and at-length fecundity models.

- [`Maturity()`](https://msetool.openmse.com/reference/Maturity.md) for
  the maturity schedule multiplied through fecundity during population.

- [`SRR()`](https://msetool.openmse.com/reference/SRR.md) for spawning
  timing within the time step.

- [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for the
  full description of how `Pars`, `Model`, and `MeanAt*` arrays
  interact.

Other fecundity:
[`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md)
