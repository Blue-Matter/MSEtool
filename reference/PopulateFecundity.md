# Populate a Fecundity Object

Populate a `Fecundity` object by generating mean-at-age values, adding
stochastic deviations, and optionally calculating fecundity-at-length.
Handles models that depend on age, length, or weight.

## Usage

``` r
PopulateFecundity(
  Fecundity,
  Ages = NULL,
  Length = NULL,
  Weight = NULL,
  Maturity = NULL,
  Years = NULL,
  nSim = 5,
  seed = NULL,
  silent = FALSE,
  CalcAtLength = FALSE,
  force = FALSE
)
```

## Arguments

- Fecundity:

  A [`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md)
  object to populate.

- Ages:

  An [`Ages()`](https://msetool.openmse.com/reference/Ages.md) object
  defining age classes.

- Length:

  A [`Length()`](https://msetool.openmse.com/reference/Length.md)
  object. Required if the fecundity model depends on length-at-age.

- Weight:

  A [`Weight()`](https://msetool.openmse.com/reference/Weight.md)
  object. Required if the fecundity model depends on weight-at-age.

- Maturity:

  A [`Maturity()`](https://msetool.openmse.com/reference/Maturity.md)
  object. Required to calculate fecundity as egg production of mature
  individuals.

- Years:

  Numeric vector of model years.

- nSim:

  Integer. Number of simulation replicates.

- seed:

  Integer. Random seed used for stochastic generation.

- silent:

  Logical. If `TRUE`, suppress informational messages.

- CalcAtLength:

  Logical. If `TRUE`, calculate fecundity-at-length values from
  age-based arrays.

- force:

  Logical. If `TRUE`, force re-population even if the object digest is
  unchanged.

## Value

A populated
[`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md)
object.

## Details

`PopulateFecundity()` handles population of mean fecundity-at-age for a
stock. Steps include:

- Structuring model parameters across `nSim` and `Years`

- Resolving the fecundity model class

- Generating mean fecundity at age, or at length if applicable

- Converting between mean-at-length and mean-at-age

- Multiplying by maturity to represent egg production of mature
  individuals

- Adding stochastic variation

## See also

[`Populate()`](https://msetool.openmse.com/reference/Populate.md),
[`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md),
[`PopulateLength()`](https://msetool.openmse.com/reference/PopulateLength.md),
[`PopulateWeight()`](https://msetool.openmse.com/reference/PopulateWeight.md),
[`PopulateMaturity()`](https://msetool.openmse.com/reference/PopulateMaturity.md)

openMSE Technical Manual: [Populating an Operating
Model](https://docs.openmse.com/concept-populate.html),
[Fecundity-at-Age](https://docs.openmse.com/tech-life-history.html#sec-tech-fecundity)

## Examples

``` r
Ages     <- AlbacoreExStock@Ages
Length   <- PopulateLength(AlbacoreExStock@Length, Ages = Ages, Years = 2000:2025, nSim = 5)
Weight   <- PopulateWeight(AlbacoreExStock@Weight, Ages = Ages, Length = Length,
  Years = 2000:2025, nSim = 5)
Maturity <- PopulateMaturity(AlbacoreExStock@Maturity, Ages = Ages,
  Length = Length, Weight = Weight, Years = 2000:2025, nSim = 5)
F_pop <- PopulateFecundity(
  AlbacoreExStock@Fecundity,
  Ages = Ages,
  Length = Length,
  Weight = Weight,
  Maturity = Maturity,
  Years = 2000:2025,
  nSim = 5,
  seed = 123,
  CalcAtLength = TRUE
)
```
