# Populate a Depletion Object

Populate a `Depletion` object by generating initial and final depletion
values across simulation replicates, and validating the reference
biomass.

## Usage

``` r
PopulateDepletion(
  Depletion,
  nSim = 5,
  seed = NULL,
  silent = FALSE,
  force = FALSE
)
```

## Arguments

- Depletion:

  A [`Depletion()`](https://msetool.openmse.com/reference/Depletion.md)
  object to populate.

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
[`Depletion()`](https://msetool.openmse.com/reference/Depletion.md)
object.

## Details

`PopulateDepletion()` handles population of initial and final depletion
values. Steps include:

- Generating stochastic values if required for `Initial` and `Final`
  slots.

- Validating that the `Reference` slot is one of the accepted types:
  `"B0"` or `"SB0"`.

- Returning a fully populated `Depletion` object.

## See also

openMSE Technical Manual: [Populating an Operating
Model](https://docs.openmse.com/concept-populate.html), [Initial
Conditions](https://docs.openmse.com/tech-historical.html#sec-tech-historical-init)

## Examples

``` r
D_pop <- PopulateDepletion(AlbacoreExStock@Depletion, nSim = 10, seed = 123)
```
