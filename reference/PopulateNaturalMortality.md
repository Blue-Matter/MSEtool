# Populate a Natural Mortality Object

Populate a `NaturalMortality` object by generating stochastic natural
mortality-at-age values, expanding parameters across simulation
replicates and years, and optionally calculating values at length.

## Usage

``` r
PopulateNaturalMortality(
  NaturalMortality,
  Ages = NULL,
  Length = NULL,
  Weight = NULL,
  Years = NULL,
  nSim = 5,
  CalcAtLength = FALSE,
  seed = NULL,
  silent = FALSE,
  force = FALSE
)
```

## Arguments

- NaturalMortality:

  A
  [`NaturalMortality()`](https://msetool.openmse.com/reference/NaturalMortality.md)
  object to populate.

- Ages:

  An [`Ages()`](https://msetool.openmse.com/reference/Ages.md) object
  defining age classes.

- Length:

  A [`Length()`](https://msetool.openmse.com/reference/Length.md)
  object. Required if the mortality model depends on length-at-age.

- Weight:

  A [`Weight()`](https://msetool.openmse.com/reference/Weight.md)
  object. Required if the mortality model depends on weight, or
  `MeanAtWeight` is supplied.

- Years:

  Numeric vector of model years.

- nSim:

  Integer. Number of simulation replicates.

- CalcAtLength:

  Logical. If `TRUE`, calculate mortality-at-length values from
  age-based arrays.

- seed:

  Integer. Random seed used for stochastic generation.

- silent:

  Logical. If `TRUE`, suppress informational messages.

- force:

  Logical. If `TRUE`, force re-population even if the object digest is
  unchanged.

## Value

A populated
[`NaturalMortality()`](https://msetool.openmse.com/reference/NaturalMortality.md)
object.

## Details

`PopulateNaturalMortality()` handles natural mortality-at-age population
for a stock, including stochastic generation and propagation across
simulations and years. Steps include:

- Structuring model parameters across `nSim` and `Years`

- Resolving the mortality model class

- Generating mean natural mortality at age or at length

- Converting between mean-at-length and mean-at-age if necessary

- Adding stochastic variation

## See also

[`Populate()`](https://msetool.openmse.com/reference/Populate.md),
[`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md),
[`PopulateLength()`](https://msetool.openmse.com/reference/PopulateLength.md)

openMSE Technical Manual: [Populating an Operating
Model](https://docs.openmse.com/concept-populate.html), [Natural
Mortality](https://docs.openmse.com/tech-life-history.html#sec-tech-m)

## Examples

``` r
Ages   <- AlbacoreExStock@Ages
Length <- PopulateLength(AlbacoreExStock@Length, Ages = Ages, Years = 2000:2025, nSim = 10)
NM <- PopulateNaturalMortality(
  AlbacoreExStock@NaturalMortality,
  Ages = Ages,
  Length = Length,
  Years = 2000:2025,
  nSim = 10,
  CalcAtLength = TRUE,
  seed = 123
)
```
