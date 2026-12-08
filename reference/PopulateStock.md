# Populate a Stock Object

Populate a `Stock` object by generating stochastic biological
quantities, expanding values across simulation replicates and years, and
filling derived age- and length-based components.

## Usage

``` r
PopulateStock(
  Stock,
  nYear,
  pYear,
  CurrentYear = NULL,
  nSim = 5,
  Seasons = 1,
  ALK = TRUE,
  AWK = TRUE,
  seed = 102,
  silent = FALSE,
  force = FALSE,
  CalcAtLength = TRUE
)
```

## Arguments

- Stock:

  A [`Stock()`](https://msetool.openmse.com/reference/Stock.md) object
  to populate.

- nYear:

  Integer. Number of historical years.

- pYear:

  Integer. Number of projection years.

- CurrentYear:

  Numeric or character. Calendar year of the final historical year.
  Defaults to the current system year if `NULL`.

- nSim:

  Integer. Number of simulation replicates.

- Seasons:

  Integer. Number of seasons per year.

- ALK:

  Logical. If `TRUE`, populate age–length keys.

- AWK:

  Logical. If `TRUE`, populate age–weight keys.

- seed:

  Integer. Random seed used for stochastic generation.

- silent:

  Logical. If `TRUE`, suppress informational messages.

- force:

  Logical. If `TRUE`, force re-population even if the object digest is
  unchanged.

- CalcAtLength:

  Logical. If `TRUE`, calculate at-length quantities from at-age arrays
  where applicable

## Value

A populated [`Stock()`](https://msetool.openmse.com/reference/Stock.md)
object.

## Details

`PopulateStock()` coordinates population of all biological components
associated with a stock, including:

- Length-at-age via
  [`PopulateLength()`](https://msetool.openmse.com/reference/PopulateLength.md)

- Weight-at-age via
  [`PopulateWeight()`](https://msetool.openmse.com/reference/PopulateWeight.md)

- Natural mortality via
  [`PopulateNaturalMortality()`](https://msetool.openmse.com/reference/PopulateNaturalMortality.md)

- Maturity via
  [`PopulateMaturity()`](https://msetool.openmse.com/reference/PopulateMaturity.md)

- Fecundity via
  [`PopulateFecundity()`](https://msetool.openmse.com/reference/PopulateFecundity.md)

- Stock–recruitment via
  [`PopulateSRR()`](https://msetool.openmse.com/reference/PopulateSRR.md)

- Spatial structure via
  [`PopulateSpatial()`](https://msetool.openmse.com/reference/PopulateSpatial.md)

- Initial depletion via
  [`PopulateDepletion()`](https://msetool.openmse.com/reference/PopulateDepletion.md)

- Process error in the numbers-at-age via
  [`PopulateProcessError()`](https://msetool.openmse.com/reference/PopulateProcessError.md)

To avoid unnecessary recomputation, a digest of the stock object and key
arguments is checked before population. If the digest is unchanged and
`force = FALSE`, the input object is returned unchanged.

## See also

[`Populate()`](https://msetool.openmse.com/reference/Populate.md),
[`PopulateOM()`](https://msetool.openmse.com/reference/PopulateOM.md)

openMSE Technical Manual: [Populating an Operating
Model](https://docs.openmse.com/concept-populate.html), [Life History
Schedules](https://docs.openmse.com/tech-life-history.html)

## Examples

``` r
Stock <- PopulateStock(
  AlbacoreExStock,
  nYear = 40,
  pYear = 20,
  nSim = 10,
  seed = 123
)
```
