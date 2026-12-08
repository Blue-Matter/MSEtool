# Populate a Weight-at-Age Object

Populate a `Weight` object by generating stochastic weight-at-age
values, expanding parameters across simulation replicates and years, and
optionally constructing age–weight keys.

## Usage

``` r
PopulateWeight(
  Weight,
  Ages = NULL,
  Length = NULL,
  Years = NULL,
  nSim = 5,
  AWK = FALSE,
  CalcAtLength = TRUE,
  seed = NULL,
  silent = FALSE,
  force = FALSE
)
```

## Arguments

- Weight:

  A [`Weight()`](https://msetool.openmse.com/reference/Weight.md) object
  to populate.

- Ages:

  An [`Ages()`](https://msetool.openmse.com/reference/Ages.md) object
  defining age classes. If `NULL`, defaults are inferred from `Weight`.

- Length:

  A [`Length()`](https://msetool.openmse.com/reference/Length.md)
  object. Required if the weight model depends on length-at-age.

- Years:

  Numeric vector of model years. If `NULL`, defaults are inferred from
  `Weight`.

- nSim:

  Integer. Number of simulation replicates.

- AWK:

  Logical. If `TRUE`, populate age–weight keys.

- CalcAtLength:

  Logical. If `TRUE`, calculate weight-at-length values from
  weight-at-age arrays.

- seed:

  Integer. Random seed used for stochastic generation.

- silent:

  Logical. If `TRUE`, suppress informational messages.

- force:

  Logical. If `TRUE`, force re-population even if the object digest is
  unchanged.

## Value

A populated
[`Weight()`](https://msetool.openmse.com/reference/Weight.md) object.

## Details

`PopulateWeight()` handles weight-at-age population for a stock,
including stochastic generation and propagation across simulations and
years. Steps include:

- Structuring model parameters across `nSim` and `Years`

- Resolving the weight model class

- Generating mean weight-at-age or weight-at-length values

- Converting between mean-at-length and mean-at-age as needed

- Optionally constructing age–weight keys if `AWK = TRUE`

- Generating random variation and coefficients of variation

## See also

[`Populate()`](https://msetool.openmse.com/reference/Populate.md),
[`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md),
[`PopulateLength()`](https://msetool.openmse.com/reference/PopulateLength.md)

openMSE Technical Manual: [Populating an Operating
Model](https://docs.openmse.com/concept-populate.html),
[Weight-at-Age](https://docs.openmse.com/tech-life-history.html#sec-tech-waa)

## Examples

``` r
Ages   <- AlbacoreExStock@Ages
Length <- PopulateLength(AlbacoreExStock@Length, Ages = Ages, Years = 2000:2025, nSim = 10)
Weight <- PopulateWeight(
  AlbacoreExStock@Weight,
  Ages = Ages,
  Length = Length,
  Years = 2000:2025,
  nSim = 10,
  AWK = TRUE,
  CalcAtLength = TRUE,
  seed = 123
)
```
