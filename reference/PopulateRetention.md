# Populate a Retention Object

Populates a `Retention` object with mean-at-age, mean-at-length, or
mean-at-weight values.

## Usage

``` r
PopulateRetention(
  Retention,
  Ages = NULL,
  Length = NULL,
  Weight = NULL,
  Maturity = NULL,
  Selectivity = NULL,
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

- Retention:

  A [`Retention()`](https://msetool.openmse.com/reference/Retention.md)
  object to populate.

- Ages:

  An [`Ages()`](https://msetool.openmse.com/reference/Ages.md) object
  defining age classes.

- Length:

  A [`Length()`](https://msetool.openmse.com/reference/Length.md)
  object. Required if the retention model depends on length-at-age.

- Weight:

  A [`Weight()`](https://msetool.openmse.com/reference/Weight.md)
  object. Required if the retention model depends on weight-at-age.

- Maturity:

  A [`Maturity()`](https://msetool.openmse.com/reference/Maturity.md)
  object. Required if `isRel = TRUE` to scale retention relative to
  maturity `L50`.

- Selectivity:

  A populated
  [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md)
  object. Optional, but recommended whenever the retention model is
  defined at length or weight: used to weight the age-length key when
  collapsing retention-at-length (or -weight) to retention-at-age, so
  that the result reflects the length distribution of fish the fleet
  actually catches at each age rather than the unconditional population
  length distribution at age. Ignored for retention models defined
  directly at age.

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
[`Retention()`](https://msetool.openmse.com/reference/Retention.md)
object.

## Details

`PopulateRetention()` handles population of retention-at-age, retention-
at-length, or retention-at-weight. Steps include:

- Resolving the retention model class and applying relative scaling to
  maturity if `isRel = TRUE`

- Generating mean retention at age, length, or weight as appropriate

- Converting between mean-at-length/weight and mean-at-age

- Adding stochastic variation

- Adding an 'Area' dimension and setting dimension names

## See also

openMSE Technical Manual: [Populating an Operating
Model](https://docs.openmse.com/concept-populate.html),
[Retention](https://docs.openmse.com/tech-fleet-schedules.html#sec-tech-retention)

## Examples

``` r
Ages     <- AlbacoreExStock@Ages
Length   <- PopulateLength(AlbacoreExStock@Length, Ages = Ages, Years = 2000:2025, nSim = 5)
Weight   <- PopulateWeight(AlbacoreExStock@Weight, Ages = Ages, Length = Length,
  Years = 2000:2025, nSim = 5)
Maturity <- PopulateMaturity(AlbacoreExStock@Maturity, Ages = Ages,
  Length = Length, Weight = Weight, Years = 2000:2025, nSim = 5)
Sel      <- PopulateSelectivity(DomeExFleet@Selectivity, Ages = Ages,
  Length = Length, Weight = Weight, Maturity = Maturity, Years = 2000:2025, nSim = 5)
Ret_pop <- PopulateRetention(
  DomeExFleet@Retention, Ages = Ages, Length = Length, Weight = Weight,
  Maturity = Maturity, Selectivity = Sel, Years = 2000:2025, nSim = 5
)
```
