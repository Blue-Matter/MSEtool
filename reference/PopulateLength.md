# Populate a Length Object

Populate a `Length` object by generating stochastic length-at-age
values, expanding parameters across simulation replicates and years, and
optionally constructing age–length keys.

## Usage

``` r
PopulateLength(
  Length,
  Ages = NULL,
  Years = NULL,
  nSim = 5,
  ALK = TRUE,
  seed = NULL,
  silent = FALSE,
  force = FALSE
)
```

## Arguments

- Length:

  A [`Length()`](https://msetool.openmse.com/reference/Length.md) object
  to populate.

- Ages:

  An [`Ages()`](https://msetool.openmse.com/reference/Ages.md) object
  defining age classes. If `NULL`, defaults ages 0:10 are used.

- Years:

  Numeric vector of model years. If `NULL`, defaults years
  `seq(1950, CurrentYear + 5)` are used.

- nSim:

  Integer. Number of simulation replicates.

- ALK:

  Logical. If `TRUE`, populate age–length keys.

- seed:

  Integer. Random seed used for stochastic generation.

- silent:

  Logical. If `TRUE`, suppress informational messages.

- force:

  Logical. If `TRUE`, force re-population even if the object digest is
  unchanged.

## Value

A populated
[`Length()`](https://msetool.openmse.com/reference/Length.md) object.

## Details

`PopulateLength()` expands length-at-age parameters and generates
stochastic realizations across simulations and years. Population
involves:

- Structuring model parameters across `nSim` and `Years`

- Resolving the length-at-age model

- Generating mean and random length-at-age values

- Expanding coefficients of variation

- Optionally constructing age–length keys

To avoid unnecessary recomputation, a digest of the length object and
key arguments is checked before population. If the digest is unchanged
and `force = FALSE`, the input object is returned unchanged.

## See also

[`Populate()`](https://msetool.openmse.com/reference/Populate.md),
[`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md)

openMSE Technical Manual: [Populating an Operating
Model](https://docs.openmse.com/concept-populate.html),
[Length-at-Age](https://docs.openmse.com/tech-life-history.html#sec-tech-laa)

## Examples

``` r
Length <- PopulateLength(
  AlbacoreExStock@Length,
  Ages = AlbacoreExStock@Ages,
  Years = 2000:2025,
  nSim = 10,
  ALK = TRUE,
  seed = 123
)
```
