# The `length` S4 Class

Defines the length-at-age schedule for a
[stock](https://msetool.openmse.com/reference/stock-class.md) object.
Objects are typically created via
[`Length()`](https://msetool.openmse.com/reference/Length.md), which
documents all parameters, validates inputs, and infers the growth model
automatically when possible.

## Details

Direct construction via
[`methods::new()`](https://rdrr.io/r/methods/new.html) is not
recommended; use
[`Length()`](https://msetool.openmse.com/reference/Length.md) instead,
which handles model inference and object validation.

The `ALK` slot is derived from `MeanAtAge`, `CVatAge`, `Dist`, and
`TruncSD` during
[`Populate()`](https://msetool.openmse.com/reference/Populate.md) and
should not be set manually.

## Slots

- `Pars`:

  `list`. Named list of growth parameters whose names correspond to
  those expected by `Model`. See
  [`LengthModels()`](https://msetool.openmse.com/reference/Length-at-Age-Models.md)
  for parameter sets and [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for
  accepted input formats.

- `Model`:

  `function` or `character(1)`. Growth model identifier, matched to one
  of
  [`LengthModels()`](https://msetool.openmse.com/reference/Length-at-Age-Models.md).
  Set automatically from the parameter names when `Pars` is supplied
  without an explicit model.

- `Units`:

  `character(1)`. Physical unit of the length measurements (e.g.,
  `"mm"`, `"cm"`). Must be accepted by
  [`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md).

- `MeanAtAge`:

  `array`. Mean length at age with named dimensions `Sim`, `Age`, and
  `Year`. Populated automatically by
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  `Pars` and `Model` are set; may also be supplied directly when `Pars`
  is empty. When `Pars` contains a matched model, any existing values
  are overwritten. See [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html).

- `CVatAge`:

  `array` or `numeric`. Coefficient of variation of length-at-age, used
  to generate the within-age-class length distribution.

- `Dist`:

  `character(1)`. Parametric distribution used for length-at-age
  variability (e.g., `"normal"`).

- `TruncSD`:

  `array` or `numeric`. Number of standard deviations at which the
  length distribution is truncated.

- `Timing`:

  `array` or `numeric`. Fractional position within the time step at
  which length is measured (`0` = start, `1` = end).

- `Random`:

  `array`. Random effects on growth parameters across simulations or
  years.

- `ALK`:

  `array`. Age-length key: the probability of belonging to each length
  class given age, derived from `MeanAtAge`, `CVatAge`, `Dist`, and
  `TruncSD`. Populated automatically; use
  [`ALK()`](https://msetool.openmse.com/reference/Length.md) to
  retrieve.

- `Classes`:

  `numeric`. Lower bounds of length bins in units of `Units`. Bin `k`
  spans `[Classes[k], Classes[k+1])`; the final bin is open-ended.

- `Misc`:

  `list`. Used internally.

## See also

- [`Length()`](https://msetool.openmse.com/reference/Length.md) for the
  constructor and accessor functions.

- [`LengthModels()`](https://msetool.openmse.com/reference/Length-at-Age-Models.md)
  for available growth models and their required \#' parameters.

- [`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md)
  for accepted unit strings.

- [`Populate()`](https://msetool.openmse.com/reference/Populate.md) for
  array population.

- [`ALK()`](https://msetool.openmse.com/reference/Length.md) to retrieve
  the age-length key. [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for the
  full description of how `Pars`, `Model`, and `MeanAtAge` interact.

Other length:
[`Length()`](https://msetool.openmse.com/reference/Length.md)
