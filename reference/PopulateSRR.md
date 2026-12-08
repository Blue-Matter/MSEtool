# Populate an SRR Object

Populate a `SRR` object by generating recruitment deviations, and
structuring values across simulation replicates and years.

## Usage

``` r
PopulateSRR(
  SRR,
  Ages = NULL,
  CurrentYear = NULL,
  Years = NULL,
  nSim = 5,
  seed = NULL,
  silent = FALSE,
  force = FALSE
)
```

## Arguments

- SRR:

  A [`SRR()`](https://msetool.openmse.com/reference/SRR.md) object to
  populate.

- Ages:

  An [`Ages()`](https://msetool.openmse.com/reference/Ages.md) object
  defining age classes.

- CurrentYear:

  Numeric. Last historical year of the operating model.

- Years:

  Numeric vector of model years.

- nSim:

  Integer. Number of simulation replicates.

- seed:

  Integer. Random seed used for stochastic generation.

- silent:

  Logical. If `TRUE`, suppress informational messages.

- force:

  Logical. If `TRUE`, force re-population even if the object digest is
  unchanged.

## Value

A populated [`SRR()`](https://msetool.openmse.com/reference/SRR.md)
object.

## Details

`PopulateSRR()` handles population of stock-recruitment parameters.
Steps include:

- Structuring model parameters across `nSim` and `Years`

- Resolving the SRR model class and relative recruitment function

- Initializing `R0`, `SD`, and `AC` parameters

- Generating historical and projection recruitment deviations

## See also

[`Populate()`](https://msetool.openmse.com/reference/Populate.md),
[`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md)

openMSE Technical Manual: [Populating an Operating
Model](https://docs.openmse.com/concept-populate.html),
[Stock-Recruitment](https://docs.openmse.com/tech-life-history.html#sec-tech-srr)

## Examples

``` r
SRR_pop <- PopulateSRR(
  AlbacoreExStock@SRR,
  Ages = AlbacoreExStock@Ages,
  CurrentYear = 2025,
  Years = 2000:2045,
  nSim = 10,
  seed = 123
)
```
