# The `weight` S4 Class

Defines the weight-at-age and weight-at-length schedules for a
[stock](https://msetool.openmse.com/reference/stock-class.md) object.
Objects are typically created via
[`Weight()`](https://msetool.openmse.com/reference/Weight.md), which
documents all parameters, validates inputs, and infers the model
automatically when possible.

## Details

Direct construction via
[`methods::new()`](https://rdrr.io/r/methods/new.html) is not
recommended; use
[`Weight()`](https://msetool.openmse.com/reference/Weight.md) instead,
which handles model inference and object validation.

The `AWK` slot is only populated during
[`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
`CVatAge` is non-`NULL`. For most applications weight variability is
propagated through the age-length key (`ALK`, see
[`Length()`](https://msetool.openmse.com/reference/Length.md)) and a
length-weight relationship rather than directly through an age-weight
distribution.

## Slots

- `Pars`:

  `list`. Named list of parameters whose names correspond to those
  expected by `Model`. See
  [`WeightModels()`](https://msetool.openmse.com/reference/Weight-Models.md)
  for parameter sets and [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for
  accepted input formats.

- `Model`:

  `function` or `character(1)`. Weight model identifier, matched to one
  of
  [`WeightModels()`](https://msetool.openmse.com/reference/Weight-Models.md).
  Set automatically from the parameter names when `Pars` is supplied
  without an explicit model.

- `Units`:

  `character(1)`. Physical unit of the weight measurements (e.g., `"g"`,
  `"kg"`). Must be accepted by
  [`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md).

- `MeanAtAge`:

  `array`. Mean weight at age with named dimensions `Sim`, `Age`, and
  `Year`. Populated automatically by
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  `Pars` and `Model` are set; may also be supplied directly when `Pars`
  is empty. When `Pars` contains a matched model, any existing values
  are overwritten. See [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html).

- `MeanAtLength`:

  `array`. Mean weight at length with named dimensions `Sim`, `Class`,
  and `Year`. Populated automatically when an at-length weight model is
  used, or may be supplied directly. Values are evaluated at the
  midpoint of each bin (halfway between consecutive lower bounds); the
  `Class` dimension is labelled by bin lower bounds (see `Classes`).
  Converted to `MeanAtAge` via the `ALK` during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  `MeanAtAge` is not already populated. See [Specifying Biological and
  Fleet Schedules](https://docs.openmse.com/concept-schedules.html).

- `CVatAge`:

  `array` or `numeric`. Coefficient of variation of weight-at-age, used
  to generate the within-age-class weight distribution and to build the
  age-weight key (`AWK`). `NULL` by default; the `AWK` is only
  constructed when this slot is populated.

- `Dist`:

  `character(1)`. Parametric distribution used for weight-at-age
  variability (e.g., `"lognormal"`).

- `TruncSD`:

  `array` or `numeric`. Number of standard deviations at which the
  weight distribution is truncated.

- `Timing`:

  `array` or `numeric`. Fractional position within the time step at
  which weight is measured (`0` = start, `1` = end).

- `Random`:

  `array`. Random effects on weight parameters across simulations or
  years.

- `AWK`:

  `array`. Age-weight key: the probability of belonging to each weight
  class given age, derived from `MeanAtAge`, `CVatAge`, `Dist`, and
  `TruncSD`. Only populated when `CVatAge` is non-`NULL`; use
  [`AWK()`](https://msetool.openmse.com/reference/Weight.md) to
  retrieve.

- `Classes`:

  `numeric`. Lower bounds of weight bins in units of `Units`. Bin `k`
  spans `[Classes[k], Classes[k+1])`; the final bin is open-ended.
  Values in `MeanAtLength` are evaluated at bin midpoints, not at these
  lower bounds.

- `Misc`:

  `list`. Used internally.

## See also

- [`Weight()`](https://msetool.openmse.com/reference/Weight.md) for the
  constructor and accessor functions.

- [`WeightModels()`](https://msetool.openmse.com/reference/Weight-Models.md)
  for available models and their required parameters.

- [`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md)
  for accepted unit strings.

- [`Populate()`](https://msetool.openmse.com/reference/Populate.md) for
  array population.

- [`AWK()`](https://msetool.openmse.com/reference/Weight.md) to retrieve
  the age-weight key.

- [`Length()`](https://msetool.openmse.com/reference/Length.md) for the
  companion length schedule, required when using at-length weight
  models.

- [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for the
  full description of how `Pars`, `Model`, and `MeanAt*` arrays
  interact.

Other weight:
[`Weight()`](https://msetool.openmse.com/reference/Weight.md)
