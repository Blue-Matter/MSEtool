# Import a JJM Assessment into an Operating Model

`ImportJJM()` imports output from the Joint Jack Mackerel model
([JJM](https://github.com/SPRFMO/jjm)) and converts it into an operating
model ([`OM()`](https://msetool.openmse.com/reference/OM.md)) with
[`ImportAssess()`](https://msetool.openmse.com/reference/ImportAssess.md).
`ReadJJM()` reads the JJM R report file (`<model>_R.rep` or
`<model>_1_R.rep`) into a list.

## Usage

``` r
ImportJJM(
  x,
  Name = NULL,
  StockName = "Stock",
  FleetNames = NULL,
  SurveyNames = NULL,
  RecAge = NULL,
  SpawnTimeFrac = NULL,
  RecSD = NULL,
  RecAC = NULL,
  NumberUnits = 1e+06,
  ProcError = "none",
  incData = TRUE,
  silent = FALSE,
  ...
)

ReadJJM(file)
```

## Arguments

- x:

  Path to the JJM R report file, or a list returned by `ReadJJM()`.

- Name:

  Character. Name of the OM. Defaults to the model name.

- StockName:

  Character. Name of the stock.

- FleetNames, SurveyNames:

  Optional character vectors overriding the fleet (`Fshry_names`) and
  index (`Index_names`) names in the report file.

- RecAge:

  Optional integer. Age of recruitment (the first age class). Inferred
  if `NULL`.

- SpawnTimeFrac:

  Optional numeric. Fraction of the year elapsed at spawning. Inferred
  if `NULL`.

- RecSD, RecAC:

  Optional numeric. Standard deviation and lag-1 autocorrelation of log
  recruitment deviations for the projections. If `NULL`, calculated from
  the historical deviations in the years the JJM stock-recruitment curve
  was fitted (`SR_Curve_fit__in_styr_endyr_1`).

- NumberUnits:

  Numeric. Scale of the JJM numbers-at-age (`SRR@Units`). Default `1e6`
  (millions of fish, with weight in kg and catch in thousand tonnes).
  Used only for labels.

- ProcError:

  Character. See
  [`ImportAssess()`](https://msetool.openmse.com/reference/ImportAssess.md).
  JJM numbers-at-age follow deterministic survival, so the default is
  `"none"`.

- incData:

  Logical. Include observed catch and indices in `OM@Data`? Default
  `TRUE`.

- silent:

  Logical. Suppress messages?

- ...:

  Additional arguments passed to
  [`ImportAssess()`](https://msetool.openmse.com/reference/ImportAssess.md),
  e.g., `nSim`, `pYear`, `Seed`, `MPStartYear`, `Interval`.

- file:

  Path to the JJM R report file (`*_R.rep`).

## Value

`ImportJJM()` returns an
[om](https://msetool.openmse.com/reference/om-class.md) object.
`ReadJJM()` returns a named list of class `JJMrep`.

## Details

The numbers-at-age (`N`), fishing mortality-at-age by fleet (`F_age_*`),
natural mortality (`M`), population weight-at-age (`wt_a_pop`),
maturity-at-age (`mature_a`), fleet weight-at-age (`wt_fsh_*`) and
predicted catch-at-age (`C_fsh_*`) are taken from the report file. The
stock-recruitment relationship is the Beverton-Holt relationship fitted
exactly to the JJM stock-recruitment curve (`stock_Rec_Curve_1`).

The age of recruitment and the fraction of the year elapsed at spawning
are not reported in the R report file. If not provided, they are
inferred:

- `RecAge`: from the lag between the recruitment year and the year of
  the spawning biomass in the `Stock_Rec` table.

- `SpawnTimeFrac`: by minimizing the difference between the JJM spawning
  biomass (`SSB`) and
  `sum(N * exp(-Z * SpawnTimeFrac) * wt_a_pop * mature_a)`.

If `incData = TRUE`, the observed catch biomass by fleet (`Obs_catch_*`)
and the abundance indices (`Obs_Survey_*`, with CV = SE / observed value
and the index selectivity `sel_ind_*` and catchability power
`Q_power_Survey_*`) are added to `OM@Data`. Indices are biomass indices
and index timing within the year is not imported. Composition data are
not imported.

The JJM model must have a single stock and a Beverton-Holt
stock-recruitment relationship.

## See also

[`Import()`](https://msetool.openmse.com/reference/Import.md),
[`ImportAssess()`](https://msetool.openmse.com/reference/ImportAssess.md),
[`CompareImport()`](https://msetool.openmse.com/reference/CompareImport.md)

openMSE Technical Manual: [Import OM from a Stock
Assessment](https://docs.openmse.com/om-import.html)
