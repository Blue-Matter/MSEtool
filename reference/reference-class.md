# Reference Points Object

The `reference` class stores biological and management reference points
derived from per-recruit, equilibrium, or dynamic population analyses.
These reference points are typically used for management strategy
evaluation, harvest control rules, and performance metrics.

## Slots

- `SPR0`:

  List or array of unfished spawning potential ratio (SPR0), by stock
  and simulation.

- `MSY`:

  An object containing MSY-based reference points such as FMSY, BMSY,
  and MSY.

- `Landings`:

  List or array of reference landings values.

- `Removals`:

  List or array of reference removals values.

- `F01`:

  List or array of fishing mortality corresponding to the 0.1 slope
  reference point.

- `FMax`:

  List or array of fishing mortality at maximum yield-per-recruit.

- `FSPR`:

  List or array of fishing mortality at user-specified
  spawning-potential-ratio targets, with a `Target` dimension.

- `FMed`:

  List or array of fishing mortality at the empirical replacement line
  (median historical recruits-per-spawner).

- `FCrash`:

  List or array of fishing mortality leading to population collapse.

- `SPRcrash`:

  List or array of spawning potential ratio at collapse.

- `MGT`:

  List or array of mean generation time reference points.

- `BLow`:

  List or array defining the B-Low biomass reference points.

- `Misc`:

  Miscellaneous list for additional reference quantities or diagnostics.

## See also

openMSE Technical Manual: [Reference
Points](https://docs.openmse.com/concept-ref-points.html)
