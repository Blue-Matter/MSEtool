# Populate a Fleet Object

Populate a `Fleet` object by generating effort, catchability,
selectivity, retention, discard mortality, and spatial closures for a
fleet.

## Usage

``` r
PopulateFleet(
  Fleet,
  Stock,
  seed = 103,
  silent = FALSE,
  force = FALSE,
  WeightFallback = NULL,
  ExtendedLength = NULL,
  ExtendedWeight = NULL,
  EffortSeed = NULL
)
```

## Arguments

- Fleet:

  A [`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) object
  to populate.

- Stock:

  A populated
  [`Stock()`](https://msetool.openmse.com/reference/Stock.md) object.

- seed:

  Integer. Random seed used for stochastic generation.

- silent:

  Logical. If `TRUE`, suppress informational messages.

- force:

  Logical. If `TRUE`, force re-population even if digest indicates the
  object is current.

- WeightFallback:

  Used internally.

- ExtendedLength:

  Used internally.

- ExtendedWeight:

  Used internally.

- EffortSeed:

  Seed for the effort draws. Default `NULL` derives it from `seed`.

## Value

A populated [`Fleet()`](https://msetool.openmse.com/reference/Fleet.md)
object.

## Details

`PopulateFleet()` performs the following steps:

- Populates fleet effort for historical years.

- Populates fleet catchability for historical and projected years.

- Populates selectivity and retention objects.

- Populates discard mortality and spatial closures.

- Initializes `WeightFleetRetained` and `WeightFleetSelected` if not
  already defined, by weighting the stock's weight-at-length by
  selectivity-at-length (`WeightFleetSelected`) or by
  selectivity-at-length times retention-at-length
  (`WeightFleetRetained`) over the age-length distribution.

## See also

[`Populate()`](https://msetool.openmse.com/reference/Populate.md),
[`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md)

openMSE Technical Manual: [Populating an Operating
Model](https://docs.openmse.com/concept-populate.html), [Fleet
Schedules](https://docs.openmse.com/tech-fleet-schedules.html)

## Examples

``` r
Stock <- PopulateStock(AlbacoreExStock, nYear = 40, pYear = 20, nSim = 10)
F_pop <- PopulateFleet(Fleet = AsympExFleet, Stock = Stock, seed = 123)
```
