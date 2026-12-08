# Import an iSCAM Model into an Operating Model

`ImportiSCAM()` is not currently available. The iSCAM importer is not
yet implemented, and calling this function returns an error. Please
contact Blue Matter support (<office@bluematterscience.com>) for help
building an operating model from an iSCAM assessment.

## Usage

``` r
ImportiSCAM(
  iSCAMdir,
  Name = "Imported iSCAM Model",
  nSim = 48,
  pYear = 30,
  Agency = "",
  Author = "",
  Email = "",
  Region = "",
  Latitude = numeric(),
  Longitude = numeric(),
  Sponsor = "",
  StockName = "iSCAM Stock",
  CommonName = NULL,
  Species = NULL,
  FleetName = "iSCAM Fleet",
  Interval = 1,
  DataLag = 0,
  MPStartYear = NULL,
  InterimAdvice = NULL,
  silent = FALSE,
  Populate = TRUE,
  Seed = 101
)
```

## Arguments

- iSCAMdir:

  Character string giving the path to a directory containing iSCAM
  output files, or a list already returned by
  [`load.iscam.files()`](https://msetool.openmse.com/reference/iSCAM.md).

- Name:

  Character string giving the name of the imported operating model.

- nSim:

  Integer specifying the number of simulations.

- pYear:

  Integer specifying the number of projection years.

- Agency, Author, Email, Region, Latitude, Longitude, Sponsor:

  Character/ numeric metadata stored on the resulting `OM`, matching
  [`ImportSS()`](https://msetool.openmse.com/reference/ImportSS.md).

- StockName, FleetName:

  Character. Names for the stock and fleet.

- CommonName, Species:

  Optional character metadata for the stock.

- Interval:

  Integer specifying the number of years between management actions.

- DataLag:

  Integer specifying the observation lag in years.

- MPStartYear:

  Numeric or `NULL`. First calendar year in which MPs are applied; see
  [`OM()`](https://msetool.openmse.com/reference/OM.md)/[om](https://msetool.openmse.com/reference/om-class.md).
  Default `NULL`.

- InterimAdvice:

  A `data.frame` or `NULL`. Fixed or stochastic TAC/Effort values for
  years before `MPStartYear`; see
  [`InterimAdvice()`](https://msetool.openmse.com/reference/InterimAdvice.md).
  Default `NULL`.

- silent:

  Logical; if `TRUE`, suppress informational output.

- Populate:

  Logical; if `TRUE` (default), populate the OM using
  [`PopulateOM()`](https://msetool.openmse.com/reference/PopulateOM.md).
  If `FALSE`, return the partially constructed OM.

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

## Value

None. The function stops with an error.

## See also

[`ImportSS()`](https://msetool.openmse.com/reference/ImportSS.md),
[`ImportBAM()`](https://msetool.openmse.com/reference/ImportBAM.md)

openMSE Technical Manual: [Import OM from a Stock
Assessment](https://docs.openmse.com/om-import.html)
