# Populate a DiscardMortality Object

Populates a `DiscardMortality` object with mean-at-age and
mean-at-length values.

## Usage

``` r
PopulateDiscardMortality(
  DiscardMortality,
  Ages = NULL,
  Length = NULL,
  Selectivity = NULL,
  Retention = NULL,
  nSim = 5,
  Years = NULL,
  nArea = 1,
  CalcAtLength = TRUE,
  seed = NULL,
  silent = FALSE,
  force = FALSE,
  replace = FALSE,
  ASKOverride = NULL
)
```

## Arguments

- DiscardMortality:

  A
  [`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)
  object to populate.

- Ages:

  An [`Ages()`](https://msetool.openmse.com/reference/Ages.md) object
  defining age classes.

- Length:

  A [`Length()`](https://msetool.openmse.com/reference/Length.md)
  object. Required if the model depends on length-at-age.

- Selectivity:

  A populated
  [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md)
  object. Optional, but recommended whenever discard mortality is
  defined at length. Ignored if either `Selectivity` or `Retention` is
  unavailable, or either's `isAtLength` is `FALSE`.

- Retention:

  A populated
  [`Retention()`](https://msetool.openmse.com/reference/Retention.md)
  object. See `Selectivity`.

- nSim:

  Integer. Number of simulation replicates.

- Years:

  Numeric vector of model years.

- nArea:

  Integer. Number of spatial areas.

- CalcAtLength:

  Logical; if `TRUE`, calculates mean-at-length from age-based arrays.

- seed:

  Integer. Random seed used for stochastic generation.

- silent:

  Logical; if `TRUE`, suppresses informational messages.

- force:

  Logical; if `TRUE`, forces re-population even if digest indicates
  object is current.

- replace:

  Used internally.

- ASKOverride:

  Used internally.

## Value

A populated
[`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)
object.

## Details

`PopulateDiscardMortality()` handles population of discard mortality at
age and optionally at length. Steps include:

- Converting mean-at-length to mean-at-age, weighted by
  `Selectivity x (1 - Retention)` when both are available and
  length-native (see `Selectivity`), otherwise via the plain
  (unweighted) age-length key

- Calculating mean-at-length from age-based arrays if
  `CalcAtLength = TRUE`

- Adding an 'Area' dimension and setting dimension names

- Handling empty objects by setting discard mortality to zero

## See also

openMSE Technical Manual: [Populating an Operating
Model](https://docs.openmse.com/concept-populate.html), [Discard
Mortality](https://docs.openmse.com/tech-fleet-schedules.html#sec-tech-discard-mortality)

## Examples

``` r
Ages   <- AlbacoreExStock@Ages
Length <- PopulateLength(AlbacoreExStock@Length, Ages = Ages, Years = 2000:2025, nSim = 5)
DM_pop <- PopulateDiscardMortality(
  DomeExFleet@DiscardMortality, Ages = Ages, Length = Length, Years = 2000:2025, nSim = 5
)
```
