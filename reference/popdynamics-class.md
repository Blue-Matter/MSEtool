# `popdynamics` Class

Stores population time-series for a single stock across simulations,
ages, years, and areas.

## Slots

- `Number`:

  Number-at-age. List of length `nStock`, each element an array with
  dimensions `Sim`, `Age`, `Year`, `Area`.

- `Biomass`:

  Total biomass. Array with dimensions `Sim`, `Stock`, `Year`.

- `SBiomass`:

  Spawning biomass. Array with dimensions `Sim`, `Stock`, `Year`.

- `SProduction`:

  Spawning production. Array with dimensions `Sim`, `Stock`, `Year`.

- `Misc`:

  Miscellaneous list for additional outputs.
