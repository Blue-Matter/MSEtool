# Populate an Imp Object

Populates the `TAC`, `Effort`, and `Size`
[impslot](https://msetool.openmse.com/reference/impslot-class.md)
sub-objects of an
[imp](https://msetool.openmse.com/reference/imp-class.md) object across
simulation replicates and years.

## Usage

``` r
PopulateImp(Imp, nSim, HistYears, ProjYears)
```

## Arguments

- Imp:

  An [imp](https://msetool.openmse.com/reference/imp-class.md) object.

- nSim:

  Integer. Number of simulation replicates.

- HistYears:

  Integer vector. Calendar years of the historical period.

- ProjYears:

  Integer vector. Calendar years of the projection period.

## Value

A populated [imp](https://msetool.openmse.com/reference/imp-class.md)
object.

## See also

[`PopulateImpSlot()`](https://msetool.openmse.com/reference/PopulateImpSlot.md),
[imp](https://msetool.openmse.com/reference/imp-class.md),
[impslot](https://msetool.openmse.com/reference/impslot-class.md)

openMSE Technical Manual: [Populating an Operating
Model](https://docs.openmse.com/concept-populate.html), [Implementing
Management
Advice](https://docs.openmse.com/concept-advice-implementation.html)
