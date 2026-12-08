# Populate a Spatial Object

Populate a `Spatial` object by validating or generating spatial
structure for a stock, including movement matrices, unfished
distributions, and relative area size.

## Usage

``` r
PopulateSpatial(
  Spatial,
  Ages = NULL,
  Years = NULL,
  nSim = 5,
  seed = NULL,
  silent = FALSE,
  force = FALSE
)
```

## Arguments

- Spatial:

  A [`Spatial()`](https://msetool.openmse.com/reference/Spatial.md)
  object to populate.

- Ages:

  An [`Ages()`](https://msetool.openmse.com/reference/Ages.md) object
  defining age classes.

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

A populated
[`Spatial()`](https://msetool.openmse.com/reference/Spatial.md) object.

## Details

`PopulateSpatial()` handles population of spatial structure for a stock.
Steps include:

- Creating a default non-spatial structure if the object is empty

- Validating supplied movement matrices and their dimensions

- Calculating unfished spatial distributions

- Generating movement probabilities and movement matrices when required

- Expanding spatial objects across simulations and years

If a movement matrix is supplied, it takes precedence and everything
that can be derived from it is updated, replacing any existing values:
`UnfishedDist` is set to the equilibrium distribution under `Movement`
([`CalcUnfishedDist()`](https://msetool.openmse.com/reference/CalcUnfishedDist.md))
and `ProbStaying` to the diagonal of `Movement` (the probability of
remaining in each area). The only supplied value still used is an
`UnfishedDist` with the same number of areas, which sets the age-0
distribution when `Movement` varies by age.

## See also

[`Populate()`](https://msetool.openmse.com/reference/Populate.md),
[`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md),
[`PopulateFleet()`](https://msetool.openmse.com/reference/PopulateFleet.md)

openMSE Technical Manual: [Populating an Operating
Model](https://docs.openmse.com/concept-populate.html), [Spatial
Structure](https://docs.openmse.com/concept-spatial.html)

## Examples

``` r
Spatial <- PopulateSpatial(
  AlbacoreExStock@Spatial,
  Ages = AlbacoreExStock@Ages,
  Years = 2000:2025,
  nSim = 10,
  seed = 123
)
```
