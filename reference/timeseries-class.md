# `Timeseries` Class

Stores detailed simulated time-series outputs including population,
catch, effort, and fishing mortality components.

## Slots

- `Number`:

  List of number-at-age arrays Stock: Sim × Age × Year × Area (x MP for
  `MSE` objects).

- `Biomass`:

  Total biomass array(Sim × Stock × Year (x MP for `MSE` objects).

- `SBiomass`:

  Spawning biomass array Sim × Stock × Year (x MP for `MSE` objects).

- `SProduction`:

  Spawning production array Sim × Stock × Year (x MP for `MSE` objects).

- `Interactions`:

  Total interaction by Stock and Fleet (biomass). Array: Sim x Stock x
  Year x Fleet (x MP for `MSE` objects).

- `Landings`:

  Total landings by Stock and Fleet (biomass). Array: Sim x Stock x Year
  x Fleet (x MP for `MSE` objects).

- `Discards`:

  Total *dead* discards by Stock and Fleet (biomass). Array: Sim x Stock
  x Year x Fleet (x MP for `MSE` objects). Fish that are released and
  survive are counted in `Interactions` but not in `Discards`, so
  `Interactions` exceeds `Landings + Discards` whenever discard
  mortality is below 1.

- `InteractAtAge`:

  List of interactions-at-age (numbers) arrays. Stock: Sim × Age × Year
  × Fleet × Area (x MP for `MSE` objects).

- `LandingsAtAge`:

  List of landings-at-age (numbers) arrays. Stock: Sim × Age × Year ×
  Fleet × Area (x MP for `MSE` objects).

- `DiscardsAtAge`:

  List of dead discards-at-age (numbers) arrays. Stock: Sim × Age × Year
  × Fleet × Area (x MP for `MSE` objects).

- `LandingsAtSize`:

  Nested list of landings-at-size (numbers) arrays Stock, Fleet: Sim ×
  Class × Year × Area (x MP for `MSE` objects).

- `DiscardsAtSize`:

  Nested list of dead discards-at-size (numbers) arrays Stock, Fleet:
  Sim × Class × Year × Area (x MP for `MSE` objects).

- `Effort`:

  Effort array Sim × Year × Fleet (x MP for `MSE` objects).

- `Distribution`:

  Fleet effort distribution by area: Sim × Year × Fleet × Area (x MP for
  `MSE` objects).

- `FInteract`:

  Apical fishing mortality for fish that interact with the fishing gear.
  Array: Sim x Stock x Year x Fleet (x MP for `MSE` objects).'

- `FDead`:

  Apical fishing mortality for fish that are killed by fishing gear.
  Array: Sim x Stock x Year x Fleet (x MP for `MSE` objects).

- `FRetain`:

  Apical fishing mortality for fish that are retained by fishers. Array:
  Sim x Stock x Year x Fleet (x MP for `MSE` objects).

- `FInteractArea`:

  Area-specific fishing mortality-at-age for fish that interact with the
  fishing gear (list by stock). Stock: Sim x Age x Year x Fleet x Area
  (x MP for `MSE` objects).

- `FDeadArea`:

  Area-specific fishing mortality-at-age of fish killed by fishing gear
  (list by stock). Stock: Sim x Age x Year x Fleet x Area (x MP for
  `MSE` objects).

- `FRetainArea`:

  Area-specific fishing mortality-at-age of retained fish (list by
  stock). Stock: Sim x Age x Year x Fleet x Area (x MP for `MSE`
  objects).

- `Misc`:

  Miscellaneous list.
