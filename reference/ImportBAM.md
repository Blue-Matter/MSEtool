# Import BAM Output into an Operating Model

Imports output from the Beaufort Assessment Model
([BAM](https://repository.library.noaa.gov/view/noaa/4847)) and converts
it into an operating model
([`OM()`](https://msetool.openmse.com/reference/OM.md)) object. Stock
and fleet objects are populated from BAM parameters and time series,
including selectivity, retention, discard mortality, recruitment
deviations, and stock-recruitment relationships.

## Usage

``` r
ImportBAM(
  Stock = "Red Snapper",
  nSim = 48,
  pYear = 30,
  StockName = NULL,
  Source = NULL,
  DiscMortDF = NULL,
  DiscFleets = NULL,
  DiscSelFleets = NULL,
  RetSelFleets = NULL,
  incData = TRUE,
  SurveyNames = NULL,
  UnitsLandings = NULL,
  UnitsDiscards = NULL,
  MPStartYear = NULL,
  InterimAdvice = NULL,
  populate = TRUE,
  silent = FALSE,
  Seed = 101
)

GetBAMOutput(Stock = "Red Snapper", type = c("rdat", "dat"))

ListBAMStocks(type = c("rdat", "dat"))
```

## Arguments

- Stock:

  Character string matching a stock name available in `bamExtras` (e.g.,
  `'Red Snapper'`), or a list of BAM output objects containing elements
  `rdat` and `dat`.

- nSim:

  Integer. Number of simulations. Default `48`.

- pYear:

  Integer. Number of projection years. Default `30`.

- StockName:

  Optional character string to override the species name taken from the
  BAM output.

- Source:

  Optional. Character string specifying the source (usually a link) for
  the OM.

- DiscMortDF:

  Optional data.frame with columns `Fleet`, `Value`, and `Year`
  specifying discard mortality rates by fleet and time block. If `NULL`,
  values are extracted directly from BAM parameters.

- DiscFleets:

  Optional named character vector mapping retain fleet names to their
  corresponding discard fleet names in the BAM output, for cases where
  naming conventions differ.

- DiscSelFleets:

  Optional named character vector mapping retain fleet names to the
  selectivity series to use for discards.

- RetSelFleets:

  Optional named character vector mapping retain fleet names to
  alternative retention selectivity series.

- incData:

  Logical. Include `Data` in the input? Default = `TRUE`

- SurveyNames:

  A character vector of user-facing names for survey indices detected in
  `BAMdata`. Must have the same length as the number of survey indices
  found (i.e. indices not matched to any fleet name). Use this to
  override the default names derived from column names. Used by
  [`ImportBAMData()`](https://msetool.openmse.com/reference/ImportBAMData.md).

- UnitsLandings:

  Optional named character vector (or list) of landings units by fleet,
  with names matching the OM fleet names. Each element must be one of:

  - `"1000 lb"` — values will be converted from thousands of pounds to
    kg.

  - `"1000 n"` — values will be multiplied by 1,000 (number in
    thousands). Fleets not named here have their units detected from the
    BAM output. Used by
    [`ImportBAMData()`](https://msetool.openmse.com/reference/ImportBAMData.md).

- UnitsDiscards:

  Optional named character vector (or list) of discard units by fleet,
  following the same convention as `UnitsLandings`. Used by
  [`ImportBAMData()`](https://msetool.openmse.com/reference/ImportBAMData.md).

- MPStartYear:

  Numeric or `NULL`. First calendar year in which MPs are applied; see
  [`OM()`](https://msetool.openmse.com/reference/OM.md)/[om](https://msetool.openmse.com/reference/om-class.md).
  Default `NULL`.

- InterimAdvice:

  A `data.frame` or `NULL`. Fixed or stochastic TAC/Effort values for
  years before `MPStartYear`; see
  [`InterimAdvice()`](https://msetool.openmse.com/reference/InterimAdvice.md).
  Default `NULL`.

- populate:

  Logical. If `TRUE` (default), calls
  [`PopulateOM()`](https://msetool.openmse.com/reference/PopulateOM.md)
  to populate the OM after construction.

- silent:

  Logical. If `TRUE`, suppresses console messages. Default `FALSE`.

- Seed:

  Integer. Random number seed for the OM (`OM@Seed`), used for all
  stochastic values generated when the OM is populated (e.g.,
  recruitment deviations, observation and implementation error, values
  sampled from parameter ranges) and for the random draws made in
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) and
  [`Project()`](https://msetool.openmse.com/reference/Project.md). OMs
  imported with the same `Seed` share these random draws; use a
  different `Seed` for each OM (or each batch of OMs) to obtain
  independent draws. Default `101`.

- type:

  Character. Format of BAM output to retrieve: `'rdat'` (default)
  returns the R data object; `'dat'` returns the raw input data.

## Value

`ImportBAM()` returns a populated OM object. `GetBAMOutput()` returns a
BAM output list of class `BAMdata` (for `type = 'rdat'`).
`ListBAMStocks()` returns a character vector of available stock names.

`ImportBAM()` requires the `bamExtras` package, which can be installed
with `pak::pkg_install('nikolaifish/bamExtras')`.

The `DiscMortDF` argument accepts a data.frame with columns:

- Fleet:

  Fleet name matching the retain fleet names in the OM.

- Value:

  Discard mortality rate (0–1).

- Year:

  The year which the value takes effect (i.e., the value applies to all
  years after this year).

When `DiscFleets`, `DiscSelFleets`, or `RetSelFleets` are provided, they
should be named character vectors where names are the retain fleet names
and values are the corresponding BAM fleet/selectivity names to use
instead of the defaults.

## Details

The numbers-at-age in the first historical year are the equilibrium
unfished numbers-at-age multiplied by `SRR@RecDevInit` (the BAM
initial-age deviations, `log.Nage.dev`) and
`Depletion@Misc$InitialAtAge` (the remaining age-specific depletion,
e.g. from initial fishing mortality). The dynamic unfished conditions
start from the equilibrium unfished numbers-at-age multiplied by
`SRR@RecDevInit` only.

Each retained fleet in the BAM output becomes an OM fleet, with its
discard fishing mortality (`F.<fleet>.D`, or the series named in
`DiscFleets`) included as discards. A discard fleet that is not linked
to a retained fleet becomes a separate OM fleet with no retention and a
discard mortality of 1, since BAM discard fishing mortality applies to
dead discards. `OM@maxF` is increased above its default if the total
apical fishing mortality across fleets in the BAM output exceeds it.

The BAM estimates and reported time series used to build the OM are
stored in `OM@Misc$Assessment`; use
[`CompareImport()`](https://msetool.openmse.com/reference/CompareImport.md)
to check that the OM reproduces the assessment.

## See also

[`Import()`](https://msetool.openmse.com/reference/Import.md),
[`CompareImport()`](https://msetool.openmse.com/reference/CompareImport.md),
[`ImportBAMData()`](https://msetool.openmse.com/reference/ImportBAMData.md)

openMSE Technical Manual: [Importing
BAM](https://docs.openmse.com/om-import.html#sec-om-import-bam)
