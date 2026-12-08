# The `maturity` S4 Class

Defines the maturity schedule for a
[stock](https://msetool.openmse.com/reference/stock-class.md) object.
Maturity may be expressed as a function of age, length, or weight.
Objects are typically created via
[`Maturity()`](https://msetool.openmse.com/reference/Maturity.md), which
documents all parameters, validates inputs, and infers the maturity
model automatically when possible.

## Details

Direct construction via
[`methods::new()`](https://rdrr.io/r/methods/new.html) is not
recommended; use
[`Maturity()`](https://msetool.openmse.com/reference/Maturity.md)
instead, which handles model inference and object validation.

Only one of `MeanAtAge`, `MeanAtLength`, or `MeanAtWeight` need be
populated; `MeanAtAge` takes precedence if more than one is present.

After [`Populate()`](https://msetool.openmse.com/reference/Populate.md),
`Semelparous` is always a `Sim × Age × Year` array. Do not test
`Semelparous(mat) == TRUE` on a populated object; check
`any(Semelparous(mat) > 0)` instead.

## Slots

- `Pars`:

  `list`. Named list of maturity model parameters whose names correspond
  to those expected by `Model`. See
  [`MaturityModels()`](https://msetool.openmse.com/reference/Maturity-Models.md)
  for parameter sets and [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for
  accepted input formats.

- `Model`:

  `function` or `character(1)`. Maturity model identifier, matched to
  one of
  [`MaturityModels()`](https://msetool.openmse.com/reference/Maturity-Models.md).
  Set automatically from the parameter names when `Pars` is supplied
  without an explicit model.

- `MeanAtAge`:

  `array`. Mean maturity-at-age with named dimensions `Sim`, `Age`, and
  `Year`. Values range from 0 (immature) to 1 (fully mature). Populated
  automatically by
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  `Pars` and `Model` are set; may also be supplied directly when `Pars`
  is empty. When `Pars` contains a matched model, any existing values
  are overwritten. See [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html).

- `MeanAtLength`:

  `array`. Mean maturity-at-length with named dimensions `Sim`, `Class`,
  and `Year`. Populated automatically when an at-length maturity model
  is used, or may be supplied directly. Values are evaluated at the
  midpoint of each bin (halfway between consecutive lower bounds); the
  `Class` dimension is labelled by bin lower bounds (see `Classes`).
  Converted to `MeanAtAge` via the `ALK` during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  `MeanAtAge` is not already populated. See [Specifying Biological and
  Fleet Schedules](https://docs.openmse.com/concept-schedules.html).

- `MeanAtWeight`:

  `array`. Mean maturity-at-weight with named dimensions `Sim`, `Class`,
  and `Year`. Populated automatically when an at-weight maturity model
  is used, or may be supplied directly. Values are evaluated at the
  midpoint of each bin; the `Class` dimension is labelled by bin lower
  bounds (see `Classes`). Converted to `MeanAtAge` via the `AWK` during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  `MeanAtAge` is not already populated. Requires a populated
  [weight](https://msetool.openmse.com/reference/weight-class.md) object
  with a non-`NULL` `CVatAge` slot (so that the `AWK` exists). See
  [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html).

- `Classes`:

  `numeric`. Age classes (in years) or lower bounds of length or weight
  bins, corresponding to the `MeanAt*` array in use. For size bins, bin
  `k` spans `[Classes[k], Classes[k+1])`; the final bin is open-ended.
  Values in `MeanAtLength`/`MeanAtWeight` are evaluated at bin
  midpoints, not at these lower bounds.

- `Semelparous`:

  `logical` or `array`. Controls post-spawning mortality. Before
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md), a
  scalar `TRUE` or `FALSE`. After
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md),
  always a `Sim × Age × Year` array where each cell gives the fraction
  of individuals at that age dying immediately after spawning. The
  default (`FALSE`) sets all cells to 0 (no post-spawn mortality).
  `TRUE` sets the array equal to `MeanAtAge`, so that post-spawn
  mortality tracks the maturity ogive — fully mature fish die with
  probability 1, fish on the ogive die proportionally, and immature fish
  are unaffected. A custom array may also be supplied directly. See
  [`Maturity()`](https://msetool.openmse.com/reference/Maturity.md) for
  details.

- `Misc`:

  `list`. Used internally.

## See also

- [`Maturity()`](https://msetool.openmse.com/reference/Maturity.md) for
  the constructor and accessor functions.

- [`MaturityModels()`](https://msetool.openmse.com/reference/Maturity-Models.md)
  for available maturity models and their required parameters.

- [`Populate()`](https://msetool.openmse.com/reference/Populate.md) for
  array population.

- [`Semelparous()`](https://msetool.openmse.com/reference/Maturity.md)
  to retrieve or set the post-spawn mortality array.

- [`Length()`](https://msetool.openmse.com/reference/Length.md) and
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md) for the
  companion schedules required by at-length and at-weight maturity
  models.

- [Specifying Biological and Fleet
  Schedules](https://docs.openmse.com/concept-schedules.html) for the
  full description of how `Pars`, `Model`, and `MeanAt*` arrays
  interact.

Other maturity:
[`Maturity()`](https://msetool.openmse.com/reference/Maturity.md)
