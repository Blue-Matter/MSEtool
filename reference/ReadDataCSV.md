# Read and Write a `data` Object as a CSV File

`ReadDataCSV()` creates a
[data](https://msetool.openmse.com/reference/data-class.md) object from
a CSV file in long format, with one row per observation.
`WriteDataCSV()` writes a
[data](https://msetool.openmse.com/reference/data-class.md) object to a
CSV file in the same format, e.g., to make a template to fill in.

## Usage

``` r
ReadDataCSV(file, Years = NULL, silent = FALSE)

WriteDataCSV(Data, file, overwrite = FALSE, silent = FALSE)
```

## Arguments

- file:

  Path to the CSV file.

- Years:

  Optional numeric vector of the historical calendar years. Defaults to
  the `FirstYear` and `LastYear` metadata rows, or else to the range of
  years in the file.

- silent:

  Logical. Suppress messages?

- Data:

  A [data](https://msetool.openmse.com/reference/data-class.md) object.

- overwrite:

  Logical. Overwrite an existing file?

## Value

`ReadDataCSV()` returns a
[data](https://msetool.openmse.com/reference/data-class.md) object.
`WriteDataCSV()` invisibly returns the data frame it wrote.

## Details

### File format

One row per observation, with columns:

|  |  |  |
|----|----|----|
| Column | Required | Description |
| `Slot` | yes | The [data](https://msetool.openmse.com/reference/data-class.md) slot: `Landings`, `Discards`, `Effort`, `CPUE`, `Survey`, `LandingsAtAge`, `DiscardsAtAge`, `LandingsAtSize`, `DiscardsAtSize`, `SurveyAtAge`, `SurveyAtSize`, or `Metadata` |
| `Name` | yes | Fleet name (catch, effort and fleet composition slots) or index name (`CPUE`, `Survey`, `SurveyAtAge`, `SurveyAtSize`). For `Metadata`, the field name |
| `Year` | yes | Calendar year of the observation. Empty for `Metadata` |
| `Season` | seasonal | Season within the year, from 1 to `Seasons`. Only used when `Seasons > 1` |
| `Class` | comps | Age class (`*AtAge`) or length-bin midpoint (`*AtSize`). Empty for other slots |
| `Value` | yes | Observed value: for composition slots, the number of fish sampled in the class (not a proportion). For `Metadata`, the field value |
| `CV` | no | Coefficient of variation of `Value` (catch, effort and index slots) |
| `Units` | no | Units of the series, e.g. `Biomass` or `Number` for catch and indices, `cm` for length compositions. One value per `Slot` and `Name` |
| `Timing` | no | Fraction of the time step when an index is observed (`CPUE`, `Survey`). Default 0 |
| `Stock` | no | The stock, or the complex, the catch, index or composition belongs to (see [data](https://msetool.openmse.com/reference/data-class.md)). Empty for data of all stocks combined. Not used for `Effort` |
| `Area` | no | Catch, effort and fleet composition slots: the operating model area, from 1 to the number of areas, of data held by area (see [data](https://msetool.openmse.com/reference/data-class.md)). Empty for data of all areas combined |
| `Joint` | no | Composition slots: `TRUE` when the compositions of the stocks of a fleet in a year are one sample (see [compdata](https://msetool.openmse.com/reference/compdata-class.md)). One value per `Slot`, `Stock` and `Name` |

`Metadata` rows set the `data` slots `Name`, `CommonName`, `Species`,
`Agency`, `Author`, `Email`, `Region`, `Latitude` and `Longitude`, the
historical years with `FirstYear` and `LastYear`, and the number of
seasons per year with `Seasons` (default 1).

Fleets are ordered by their first appearance in any catch, effort or
composition slot, and every one of these slots has the same fleets in
that order; a fleet with no rows in a slot is `NA` there. Indices are
ordered by their first appearance within each index slot. Years without
rows are `NA`. For the catch, index and composition slots, rows with a
`Stock` give stock-specific data, held in a list named by `Stock`; in a
slot with any `Stock` values, every row must give its `Stock` (the
complex name for data of all stocks combined). Likewise, in a slot
element with any `Area` values, every row must give its `Area`; the data
have a trailing `Area` dimension with one entry per area from 1 to the
largest `Area`. In the composition slots, a class with no row in a year
and fleet that has other rows is 0, so only non-zero counts need to be
listed. All fleets in a composition slot share one set of classes, the
sorted classes in the file, so a class must appear in at least one row
(with value 0 if need be) to be included. `WriteDataCSV()` writes every
class, including zeros, in each year with data.

### Seasonal data

With `Seasons > 1`, each row is identified by `Year` and `Season`, and
the time steps of the `data` object are the decimal years from
[`CalcYears()`](https://msetool.openmse.com/reference/Years.md) for
`FirstYear` to `LastYear`. `Seasons` must be one of the values accepted
by
[`CalcTSUnits()`](https://msetool.openmse.com/reference/CalcTSUnits.md).
In a seasonal file, a row with an empty `Season` may instead give the
decimal time step in `Year`. `WriteDataCSV()` numbers the time steps
within each calendar year as seasons, and omits the `Season` column for
annual data.

## See also

openMSE Technical Manual: [The Data
Object](https://docs.openmse.com/mp-data-object.html)

## Examples

``` r
file <- system.file("extdata", "ExampleData.csv", package = "MSEtool")
dat <- ReadDataCSV(file)
#> ✔ Read ExampleData.csv: 2011-2025; CPUE (1), Discards (2), Effort (2), Landings (2), LandingsAtAge (2), LandingsAtSize (2), Survey (1).
dat
#> 
#> ── A  `?MSEtool::data-class()` Object ──
#> 
#> `Name`: "Example data"
#> `CommonName`: "Example fish"
#> `Species`: "Piscis exemplaris"
#> `Agency`: "Example agency"
#> `Author`: not specified
#> `Email`: not specified
#> `Region`: "Example region"
#> `Latitude`: -30
#> `Longitude`: 150
#> `Years`: 2011, 2012, 2013, 2014, 2015, 2016, 2017, 2018, 2019, 2020, 2021,
#> 2022, 2023, 2024, and 2025
#> `YearLH`: 2025
#> `Seasons`: 1
#> `nArea`: 1
#> `LifeHistory`: a MSEtool::lifehistorydata-class
#> (<ide:help:MSEtool::lifehistorydata-class>) object
#> `Exploitation`: an MSEtool::exploitationdata-class
#> (<ide:help:MSEtool::exploitationdata-class>) object
#> `Reference`: a MSEtool::referencedata-class
#> (<ide:help:MSEtool::referencedata-class>) object
#> `Effort`: an MSEtool::effortdata-class (<ide:help:MSEtool::effortdata-class>)
#> object
#> `Landings`: a MSEtool::catchdata-class (<ide:help:MSEtool::catchdata-class>)
#> object
#> `Discards`: a MSEtool::catchdata-class (<ide:help:MSEtool::catchdata-class>)
#> object
#> `CPUE`: an MSEtool::indicesdata-class (<ide:help:MSEtool::indicesdata-class>)
#> object
#> `Survey`: an MSEtool::indicesdata-class (<ide:help:MSEtool::indicesdata-class>)
#> object
#> `LandingsAtAge`: a MSEtool::compdata-class (<ide:help:MSEtool::compdata-class>)
#> object
#> `DiscardsAtAge`: a MSEtool::compdata-class (<ide:help:MSEtool::compdata-class>)
#> object
#> `LandingsAtSize`: a MSEtool::compdata-class
#> (<ide:help:MSEtool::compdata-class>) object
#> `DiscardsAtSize`: a MSEtool::compdata-class
#> (<ide:help:MSEtool::compdata-class>) object
#> `SurveyAtAge`: a MSEtool::compdata-class (<ide:help:MSEtool::compdata-class>)
#> object
#> `SurveyAtSize`: a MSEtool::compdata-class (<ide:help:MSEtool::compdata-class>)
#> object
#> `Advice`: an MSEtool::advicedata-class (<ide:help:MSEtool::advicedata-class>)
#> object

WriteDataCSV(dat, file.path(tempdir(), "ExampleData.csv"), overwrite = TRUE)
#> ✔ Wrote 436 rows to /tmp/RtmpoLWI7K/ExampleData.csv.
```
