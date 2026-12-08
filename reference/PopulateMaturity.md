# Populate a Maturity Object

Populate a `Maturity` object by generating maturity-at-age or
maturity-at-weight values for a stock, expanding parameters across
simulation replicates and years, and optionally calculating values at
length.

## Usage

``` r
PopulateMaturity(
  Maturity,
  Ages = NULL,
  Length = NULL,
  Weight = NULL,
  Years = NULL,
  nSim = 5,
  seed = NULL,
  silent = FALSE,
  CalcAtLength = FALSE,
  force = FALSE
)
```

## Arguments

- Maturity:

  A [`Maturity()`](https://msetool.openmse.com/reference/Maturity.md)
  object to populate.

- Ages:

  An [`Ages()`](https://msetool.openmse.com/reference/Ages.md) object
  defining age classes.

- Length:

  A [`Length()`](https://msetool.openmse.com/reference/Length.md)
  object. Required if the maturity model depends on length-at-age.

- Weight:

  A [`Weight()`](https://msetool.openmse.com/reference/Weight.md)
  object. Required if the maturity model depends on weight-at-age.

- Years:

  Numeric vector of model years.

- nSim:

  Integer. Number of simulation replicates.

- seed:

  Integer. Random seed used for stochastic generation.

- silent:

  Logical. If `TRUE`, suppress informational messages.

- CalcAtLength:

  Logical. If `TRUE`, calculate maturity-at-length values from age-based
  arrays.

- force:

  Logical. If `TRUE`, force re-population even if the object digest is
  unchanged.

## Value

A populated
[`Maturity()`](https://msetool.openmse.com/reference/Maturity.md)
object.

## Details

`PopulateMaturity()` handles population of maturity-at-age or
maturity-at-weight for a stock. Steps include:

- Structuring model parameters across `nSim` and `Years`

- Resolving the maturity model class

- Generating mean maturity at age, at length, or at weight as
  appropriate

- Converting between mean-at-length/weight and mean-at-age

- Adding stochastic variation

- Setting semelparous array if applicable

## See also

[`Populate()`](https://msetool.openmse.com/reference/Populate.md),
[`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md),
[`PopulateLength()`](https://msetool.openmse.com/reference/PopulateLength.md),
[`PopulateWeight()`](https://msetool.openmse.com/reference/PopulateWeight.md)

openMSE Technical Manual: [Populating an Operating
Model](https://docs.openmse.com/concept-populate.html),
[Maturity-at-Age](https://docs.openmse.com/tech-life-history.html#sec-tech-maturity)

## Examples

``` r
Ages   <- AlbacoreExStock@Ages
Length <- PopulateLength(AlbacoreExStock@Length, Ages = Ages, Years = 2000:2025, nSim = 10)
Weight <- PopulateWeight(AlbacoreExStock@Weight, Ages = Ages, Length = Length,
  Years = 2000:2025, nSim = 10)
M <- PopulateMaturity(
  AlbacoreExStock@Maturity,
  Ages = Ages,
  Length = Length,
  Weight = Weight,
  Years = 2000:2025,
  nSim = 10,
  CalcAtLength = TRUE,
  seed = 123
)
```
