# The `naturalmortality` S4 Class

Defines the natural mortality schedule for a
[stock](https://msetool.openmse.com/reference/stock-class.md) object.
Mortality may be expressed as a function of age or length, and may vary
across simulations and years. Objects are typically created via
[`NaturalMortality()`](https://msetool.openmse.com/reference/NaturalMortality.md),
which documents all parameters, validates inputs, and infers the
mortality model automatically when possible.

## Details

Direct construction via
[`methods::new()`](https://rdrr.io/r/methods/new.html) is not
recommended; use
[`NaturalMortality()`](https://msetool.openmse.com/reference/NaturalMortality.md)
instead, which handles model inference and object validation.

Rates in `MeanAtAge` are instantaneous mortality values (*M*) expressed
over the period defined by `Units`. For seasonal models, set `Units` to
match the season length so that within-step rates are scaled correctly
during
[`Populate()`](https://msetool.openmse.com/reference/Populate.md).

## Slots

- `Pars`:

  `list`. Named list of natural mortality parameters whose names
  correspond to those expected by `Model`. See
  [`NaturalMortalityModels()`](https://msetool.openmse.com/reference/NaturalMortality-Models.md)
  for parameter sets and [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for
  accepted input formats.

- `Model`:

  `function` or `character(1)`. Natural mortality model identifier,
  matched to one of
  [`NaturalMortalityModels()`](https://msetool.openmse.com/reference/NaturalMortality-Models.md).
  Set automatically from the parameter names when `Pars` is supplied
  without an explicit model.

- `Units`:

  `character(1)`. Time unit in which mortality rates are expressed
  (e.g., `"year"` for instantaneous annual mortality). Must be accepted
  by
  [`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md)
  and match those used in
  [`Ages()`](https://msetool.openmse.com/reference/Ages.md).

- `MeanAtAge`:

  `array`. Mean instantaneous natural mortality at age with named
  dimensions `Sim`, `Age`, and `Year`. Populated automatically by
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  `Pars` and `Model` are set; may also be supplied directly when `Pars`
  is empty. When `Pars` contains a matched model, any existing values
  are overwritten. See [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html).

- `MeanAtLength`:

  `array`. Mean natural mortality at length with named dimensions `Sim`,
  `Class`, and `Year`. Populated automatically when an at-length
  mortality model is used, or may be supplied directly. Values are
  evaluated at the midpoint of each bin (halfway between consecutive
  lower bounds); the `Class` dimension is labelled by bin lower bounds
  (see `Classes`). Converted to `MeanAtAge` via the `ALK` during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  `MeanAtAge` is not already populated. See [Specifying Biological and
  Fleet Schedules](https://docs.openmse.com/concept-schedules.html).

- `MeanAtWeight`:

  `array`. Mean natural mortality at weight with named dimensions `Sim`,
  `Class`, and `Year`. Populated automatically when an at-weight
  mortality model is used, or may be supplied directly. Values are
  evaluated at the midpoint of each bin; the `Class` dimension is
  labelled by bin lower bounds (see `Classes`). Converted to `MeanAtAge`
  via the `AWK` during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  `MeanAtAge` is not already populated. Requires a populated
  [weight](https://msetool.openmse.com/reference/weight-class.md) object
  with a non-`NULL` `CVatAge` slot (so that the `AWK` exists). See
  [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html).

- `Random`:

  `array`. Not used.

- `Classes`:

  `numeric`. Age classes (in years) or lower bounds of length or weight
  bins, corresponding to the `MeanAt*` array in use. For length bins,
  bin `k` spans `[Classes[k], Classes[k+1])`; the final bin is
  open-ended. Values in `MeanAtLength` are evaluated at bin midpoints,
  not at these lower bounds.

- `Misc`:

  `list`. Used internally.

## See also

- [`NaturalMortality()`](https://msetool.openmse.com/reference/NaturalMortality.md)
  for the constructor and accessor functions.

- [`NaturalMortalityModels()`](https://msetool.openmse.com/reference/NaturalMortality-Models.md)
  for available models and their required parameters.

- [`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md)
  for accepted unit strings.

- [`Populate()`](https://msetool.openmse.com/reference/Populate.md) for
  array population.

- [`Length()`](https://msetool.openmse.com/reference/Length.md) for the
  companion length schedule, required when using at-length mortality
  models.

- [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for the
  full description of how `Pars`, `Model`, and `MeanAt*` arrays
  interact.

Other naturalmortality:
[`NaturalMortality()`](https://msetool.openmse.com/reference/NaturalMortality.md)
