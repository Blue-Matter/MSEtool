# The `advice` S4 Class

The `advice` class defines management advice produced by a management
procedure. Advice may include output controls (e.g. total allowable
catch), input controls (e.g. effort), spatial controls (closures), gear
effects, direct fishing mortality rates, or bag-limit regulations. See
[`Advice()`](https://msetool.openmse.com/reference/Advice.md) for
details on valid entries and options for each slot.

## Slots

- `TAC`:

  Numeric vector length `1` or numeric length `nFleet` specifying total
  allowable catch in units of `TACUnit`.

- `TACType`:

  Character. Does the TAC refer to `"Removals"` (default) or
  `"Landings"`. Either length `1` (applied to all fleets) or a character
  vector of length `nFleet`.

- `TACUnit`:

  Character. Units of the TAC: `"Biomass"` (default) or `"Number"`.
  Either length 1 (applied to all fleets) or a character vector of
  length `nFleet`.

- `Effort`:

  Numeric vector length `1` or numeric length `nFleet` specifying
  relative or absolute fishing effort (in units of
  `Fleet@Effort@Effort`). Can also be a matrix with dimensions `nFleet`
  x `nArea` to set area-specific effort limits.

- `EffType`:

  Character. Are effort regulations relative to last historical year
  (`"Rel"`) or absolute (`"Abs"`; in units of
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md)). Either
  length 1 (applied to all fleets) or a character vector of length
  `nFleet`. Default is `"Rel"`.

- `Closure`:

  Numeric vector length `nArea` or array with dimensions `nFleet` x
  `nArea` specifyin an area open (`1`; default) or closed (`0`) to
  fishing.

- `Selectivity`:

  A
  [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md)
  object or an `nFleet` long list of
  [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md)
  objects defining gear selectivity prescribed by the `MP`

- `Retention`:

  A [`Retention()`](https://msetool.openmse.com/reference/Retention.md)
  object or an `nFleet` long list of
  [`Retention()`](https://msetool.openmse.com/reference/Retention.md)
  objects defining retention prescribed by the `MP`

- `DiscardMortality`:

  A
  [`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)
  object or an `nFleet` long list of
  [`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)
  objects defining discard mortality set in the `MP`

- `BagLimit`:

  Numeric vector or `NULL`. Bag limit in fish per angler per trip (when
  `LimitType = "angler"`) or fish per vessel per trip (when
  `LimitType = "boat"`), for this stock's catch by each fleet. Either
  length 1 (applied to all fleets) or a numeric vector of length
  `nFleet` for fleet-specific limits. `NULL` (default) means no bag
  limit regulation is active. `NA` for a given fleet position means no
  limit applies to that fleet. An aggregate bag limit pooling several
  stocks under one fleet is set separately via
  [`AggregateBagLimit()`](https://msetool.openmse.com/reference/AggregateBagLimit.md)
  (`mmp` management procedures only); a stock's own `BagLimit` then acts
  as an optional species-specific sub-cap within that pooled limit. See
  [`Advice()`](https://msetool.openmse.com/reference/Advice.md).

- `LimitType`:

  Character or `NULL`. Specifies whether `BagLimit` is per-angler
  (`"angler"`; default) or per-vessel (`"boat"`) regulations. Either
  length 1 (applied to all fleets) or a character vector of length
  `nFleet`. See
  [`Advice()`](https://msetool.openmse.com/reference/Advice.md).

- `ClosureMode`:

  Character or `NULL`. Determines what happens to fish beyond the bag
  limit: `"discard"` (default) releases them, with discard mortality
  applied via the fleet's
  [`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)
  object; `"stop"` ends fishing on a trip once the bag is reached, so
  they are never caught. Either length 1 (applied to all fleets) or a
  character vector of length `nFleet`. See
  [`Advice()`](https://msetool.openmse.com/reference/Advice.md).

- `Misc`:

  Miscellaneous list. Will be passed to `Data@Misc` in following time
  steps.

- `Log`:

  `list`. Internal named list storing diagnostics, warnings, and
  assumptions recorded during processing. See
  [`Log()`](https://msetool.openmse.com/reference/Log.md). Not intended
  for direct user access.

## See also

[`Advice()`](https://msetool.openmse.com/reference/Advice.md),
[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md),
[`Retention()`](https://msetool.openmse.com/reference/Retention.md),
[`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)

openMSE Technical Manual: [The Advice
Object](https://docs.openmse.com/mp-advice-object.html)
