# The `depletion` S4 Class

Defines the initial and final depletion assumptions for a
[stock](https://msetool.openmse.com/reference/stock-class.md) object,
expressed relative to a reference biomass. Objects are typically created
via [`Depletion()`](https://msetool.openmse.com/reference/Depletion.md),
which documents all parameters and validates inputs. This object is
optional — see *Default Behaviour* in
[`Depletion()`](https://msetool.openmse.com/reference/Depletion.md) for
what happens when it is omitted.

## Details

Direct construction via
[`methods::new()`](https://rdrr.io/r/methods/new.html) is not
recommended; use
[`Depletion()`](https://msetool.openmse.com/reference/Depletion.md)
instead, which validates inputs.

Both `Initial` and `Final` may remain `NULL` after
[`Populate()`](https://msetool.openmse.com/reference/Populate.md) —
`NULL` indicates the slot is not in use rather than an uninitialised
state. When both are `NULL`, the `depletion` object has no effect on
model behaviour.

## Slots

- `Initial`:

  `array` or `NULL`. Depletion relative to `Reference` in the first
  historical time step, as a `nSim`-length array after
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md).
  Before population, may be `NULL` (stock assumed dynamic unfished at
  the start of the historical period), a scalar, a length-2 bounds
  vector, or a length-`nSim` vector. See
  [`Depletion()`](https://msetool.openmse.com/reference/Depletion.md)
  for full details.

- `Final`:

  `array` or `NULL`. Target depletion relative to `Reference` in the
  terminal historical time step, as a `nSim`-length array after
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md).
  When populated, the `Efficiency` parameter in
  [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md)
  is optimised to achieve this depletion level, overwriting any existing
  `Efficiency` values. When `NULL`, no optimisation occurs and
  [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md)
  must be populated directly. For stocks linked by `SRR@SPFrom`, the
  target of the source stock applies to the linked group. See
  [`Depletion()`](https://msetool.openmse.com/reference/Depletion.md)
  for full details.

- `Reference`:

  `character(1)`. Reference biomass used to scale depletion values:
  `"B0"` (total unfished biomass, default) or `"SB0"` (spawning biomass
  at unfished equilibrium).

- `Misc`:

  `list`. Used internally.

## See also

- [`Depletion()`](https://msetool.openmse.com/reference/Depletion.md)
  for the constructor and accessor functions.

- [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md)
  for the fleet catchability object whose `Efficiency` parameter is
  optimised when `Final` is populated.

- [`Populate()`](https://msetool.openmse.com/reference/Populate.md) for
  array population.

- [`Stock()`](https://msetool.openmse.com/reference/Stock.md) for the
  enclosing stock constructor.

Other depletion:
[`Depletion()`](https://msetool.openmse.com/reference/Depletion.md)
