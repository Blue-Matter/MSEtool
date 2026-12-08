# Populate a Selectivity Object

Populate a `Selectivity` object by generating selectivity-at-age,
selectivity-at-length, or selectivity-at-weight values for a fleet.

## Usage

``` r
PopulateSelectivity(
  Selectivity,
  Ages = NULL,
  Length = NULL,
  Weight = NULL,
  Maturity = NULL,
  nSim = 5,
  Years = NULL,
  nArea = 1,
  CalcAtLength = TRUE,
  seed = NULL,
  silent = FALSE,
  CheckMaxValue = TRUE,
  replace = FALSE,
  ASKOverride = NULL,
  force = FALSE
)
```

## Arguments

- Selectivity:

  A
  [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md)
  object to populate.

- Ages:

  An [`Ages()`](https://msetool.openmse.com/reference/Ages.md) object
  defining age classes.

- Length:

  A [`Length()`](https://msetool.openmse.com/reference/Length.md)
  object. Required if the selectivity model depends on length-at-age.

- Weight:

  A [`Weight()`](https://msetool.openmse.com/reference/Weight.md)
  object. Required if the selectivity model depends on weight-at-age.

- Maturity:

  A [`Maturity()`](https://msetool.openmse.com/reference/Maturity.md)
  object. Required if `isRel = TRUE` to scale selectivity relative to
  maturity `L50`.

- nSim:

  Integer. Number of simulation replicates.

- Years:

  Numeric vector of model years.

- nArea:

  Integer. Number of spatial areas.

- CalcAtLength:

  Logical. If `TRUE`, calculate selectivity-at-length values from
  age-based arrays.

- seed:

  Integer. Random seed used for stochastic generation.

- silent:

  Logical. If `TRUE`, suppress informational messages.

- CheckMaxValue:

  Logical. If `TRUE`, ensure selectivity has a maximum value of 1 across
  age classes.

- replace:

  Used interally.

- ASKOverride:

  Used internally.

- force:

  Logical. If `TRUE`, force re-population even if the object digest is
  unchanged.

## Value

A populated
[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md)
object.

## Details

`PopulateSelectivity()` performs the following steps:

- Structures selectivity parameters across simulation replicates, years,
  and areas.

- Resolves the selectivity model class and applies relative scaling to
  maturity if `isRel = TRUE`.

- Generates mean selectivity-at-age, selectivity-at-length, or
  selectivity-at-weight depending on the model.

- Converts between mean-at-length/weight and mean-at-age.

- Ensures maximum selectivity does not exceed 1 if
  `CheckMaxValue = TRUE`.

- Adds an area dimension to all arrays and sets dimension names.

## See also

openMSE Technical Manual: [Populating an Operating
Model](https://docs.openmse.com/concept-populate.html),
[Selectivity](https://docs.openmse.com/tech-fleet-schedules.html#sec-tech-selectivity)

## Examples

``` r
Ages     <- AlbacoreExStock@Ages
Length   <- PopulateLength(AlbacoreExStock@Length, Ages = Ages, Years = 2000:2025, nSim = 10)
Weight   <- PopulateWeight(AlbacoreExStock@Weight, Ages = Ages, Length = Length,
  Years = 2000:2025, nSim = 10)
Maturity <- PopulateMaturity(AlbacoreExStock@Maturity, Ages = Ages,
  Length = Length, Weight = Weight, Years = 2000:2025, nSim = 10)
S_pop <- PopulateSelectivity(
  Selectivity = AsympExFleet@Selectivity,
  Ages = Ages,
  Length = Length,
  Weight = Weight,
  Maturity = Maturity,
  Years = 2000:2025,
  nSim = 10
)
```
