# Construct simulation arrays over common OM dimensions

Internal helper functions for constructing arrays (and stock-indexed
lists of arrays) over common operating model dimensions such as
simulation, stock, age or class, year, fleet, area, and management
procedure (MP).

## Usage

``` r
.ArraySimStockAgeTimeArea(Sims, Stocks, Ages, Years, Areas, default = 0)

.ArraySimAge(
  OM,
  Period = c("Historical", "Projection", "All"),
  stock = 1,
  default = 0
)

.ListArraySimAge(
  OM,
  Period = c("Historical", "Projection", "All"),
  default = 0
)

.ArraySimAgeTime(
  OM,
  Period = c("Historical", "Projection", "All"),
  stock = 1,
  default = 0,
  Years = NULL
)

.ListArraySimAgeTime(
  OM,
  Period = c("Historical", "Projection", "All"),
  default = 0,
  Years = NULL
)

.ArraySimAgeTimeArea(
  OM,
  Period = c("Historical", "Projection", "All"),
  stock = 1,
  default = 0,
  Years = NULL
)

.ListArraySimAgeTimeArea(
  OM,
  Period = c("Historical", "Projection", "All"),
  default = 0,
  Years = NULL
)

.ArraySimAgeTimeFleet(
  OM,
  Period = c("Historical", "Projection", "All"),
  stock = 1,
  default = 0,
  Years = NULL
)

.ListArraySimAgeTimeFleet(
  OM,
  Period = c("Historical", "Projection", "All"),
  default = 0,
  Years = NULL
)

.ArraySimAgeTimeFleetArea(
  OM,
  Period = c("Historical", "Projection", "All"),
  stock = 1,
  default = 0,
  Years = NULL
)

.ListArraySimAgeTimeFleetArea(
  OM,
  Period = c("Historical", "Projection", "All"),
  default = 0,
  Years = NULL
)

.ArraySimClassYearArea(
  OM,
  Period = c("Historical", "Projection", "All"),
  stock = 1,
  fleet = 1,
  default = 0,
  Years = NULL
)

.ListArraySimClassTimeFleetArea(
  OM,
  Period = c("Historical", "Projection", "All"),
  default = 0,
  Years = NULL
)

.ArraySimAgeTimeMPArea(
  OM,
  Period = c("Historical", "Projection", "All"),
  MPs = NULL,
  stock = 1,
  default = 0,
  Years = NULL
)

.ListArraySimAgeTimeAreaMP(
  OM,
  Period = c("Historical", "Projection", "All"),
  MPs = NULL,
  default = 0,
  Years = NULL
)

.ArraySimAgeTimeFleetAreaMP(
  OM,
  Period = c("Historical", "Projection", "All"),
  MPs = NULL,
  stock = 1,
  default = 0,
  Years = NULL
)

.ListArraySimAgeTimeFleetAreaMP(
  OM,
  Period = c("Historical", "Projection", "All"),
  MPs = NULL,
  default = 0,
  Years = NULL
)

.ArraySimClassYearAreaMP(
  OM,
  Period = c("Historical", "Projection", "All"),
  MPs = NULL,
  stock = 1,
  fleet = 1,
  default = 0,
  Years = NULL
)

.ListArraySimClassTimeFleetAreaMP(
  OM,
  Period = c("Historical", "Projection", "All"),
  MPs = NULL,
  default = 0,
  Years = NULL
)

.ArraySimStockTimeMP(
  OM,
  Period = c("Historical", "Projection", "All"),
  MPs = NULL,
  stock = 1,
  default = 0,
  Years = NULL
)

.ArraySimStockTimeFleetMP(
  OM,
  Period = c("Historical", "Projection", "All"),
  MPs = NULL,
  stock = 1,
  default = 0,
  Years = NULL
)

.ArraySimAgeTimeFleetMP(
  OM,
  Period = c("Historical", "Projection", "All"),
  MPs = NULL,
  stock = 1,
  default = 0,
  Years = NULL
)

.ListArraySimAgeTimeFleetMP(
  OM,
  Period = c("Historical", "Projection", "All"),
  MPs = NULL,
  default = 0,
  Years = NULL
)

.ListArraySimTimeFleetAreaMP(
  OM,
  Period = c("Historical", "Projection", "All"),
  MPs = NULL,
  default = 0,
  Years = NULL
)
```

## Arguments

- Years:

  Optional subset of model years.

- default:

  Scalar value used to initialize arrays.

- OM:

  An operating model object.

- Period:

  Character string indicating the model period (`"Historical"`,
  `"Projection"`, or `"All"`).

- stock:

  Integer stock index (for single-stock array constructors).

- fleet:

  Integer fleet index (for fleet-specific class arrays).

- MPs:

  Optional character vector of management procedure names.

## Details

Each `Array*` function returns a single array with named dimensions,
while corresponding `ListArray*` functions return named lists indexed by
stock.

Dimension conventions:

- `Sim` — simulation index (`1:nSim`)

- `Stock` — stock names from OM metadata

- `Age` — age classes

- `Class` — selectivity classes defined by fleet selectivity

- `Year` — model years, optionally restricted via `Years`

- `Fleet` — fleet names from OM metadata

- `Area` — spatial areas (`1:nAreas`)

- `MP` — management procedure identifiers

All arrays are initialized to a constant value supplied via `default`
and include fully named dimensions for downstream safety and clarity.

These functions are not exported and are intended for internal use when
constructing or populating operating model components.
