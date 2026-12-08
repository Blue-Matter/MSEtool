# Import SS3 data into a Data object

Reads a parsed SS3 report and populates a
[data](https://msetool.openmse.com/reference/data-class.md) object with
catch, index, and composition data.

## Usage

``` r
ImportSSData(
  SSDir,
  Name = "Imported by ImportSSData",
  CommonName = "",
  Species = "",
  LengthUnits = "cm",
  CatchUnits = c("SS3", "Biomass"),
  FleetNames = NULL,
  StockName = NULL,
  silent = FALSE,
  ...
)
```

## Arguments

- SSDir:

  Character vector of SS3 report directories, or a pre-parsed
  [`r4ss::SS_output`](https://r4ss.github.io/r4ss/reference/SS_output.html)
  list or `RepList` object returned by
  [`ImportSSReport()`](https://msetool.openmse.com/reference/ImportSSReport.md).

- Name:

  Character; name for the `Data` object

- CommonName:

  Character; common name of the species

- Species:

  Character; scientific name of the species

- LengthUnits:

  Character string giving the physical unit of length composition bins
  (e.g., `"cm"`, `"mm"`, `"inch"`; see
  [`ValidUnits()`](https://msetool.openmse.com/reference/ValidUnits.md)).
  Not reported by SS3/`r4ss`; `"cm"` is the near-universal SS3
  convention. Default `"cm"`.

- CatchUnits:

  Character. `'SS3'` (default) imports the catch of each fleet in its
  SS3 catch units; `'Biomass'` imports the catch of every fleet in
  biomass. See
  [`ImportSS()`](https://msetool.openmse.com/reference/ImportSS.md).

- FleetNames:

  Optional character vector of names for the SS3 fishing fleets, in SS3
  fleet order, used for their catch, CPUE, and composition data. If
  `NULL`, the SS3 fleet names are used.

- StockName:

  Optional character vector of stock names (see
  [`ImportSS()`](https://msetool.openmse.com/reference/ImportSS.md)),
  used to name sex-specific composition data. If `NULL`, `"Female"` and
  `"Male"` for a two-sex model.

- silent:

  Logical; suppress progress messages (default FALSE)

- ...:

  Additional arguments passed to `ImportSSReport`

## Value

A populated [`Data()`](https://msetool.openmse.com/reference/Data.md)
object

## Details

Compositions of fishing fleets go to `LandingsAtAge`, `DiscardsAtAge`,
`LandingsAtSize`, and `DiscardsAtSize`, and compositions of survey
fleets to `SurveyAtAge` and `SurveyAtSize`, in the SS3 data bins (the
age and length bins of the data file, not the population bins; see the
Bins section of
[`CompData()`](https://msetool.openmse.com/reference/CompData.md)). For
a two-sex model, compositions reported by sex are stored in a list named
by stock (see
[data](https://msetool.openmse.com/reference/data-class.md)): SS3
`Sexes = 0` compositions are held under the complex name, `Sexes = 1`
and `2` under the female or male stock, and `Sexes = 3` under both
stocks with the fleet `Joint`.

## See also

openMSE Technical Manual: [Importing Stock
Synthesis](https://docs.openmse.com/om-import.html#sec-om-import-ss3)
