# Populate Effort Observation Error

Populate an
[effortobs](https://msetool.openmse.com/reference/effortobs-class.md)
object by expanding CV, generating stochastic error arrays, and
generating multiplicative bias across simulations.

## Usage

``` r
PopulateEffortObs(Effort, nSim, HistYears, ProjYears)
```

## Arguments

- Effort:

  An
  [effortobs](https://msetool.openmse.com/reference/effortobs-class.md)
  object.

- nSim:

  Integer. Number of simulation replicates.

- HistYears:

  Integer vector. Calendar years of the historical period.

- ProjYears:

  Integer vector. Calendar years of the projection period.

## Value

A populated
[effortobs](https://msetool.openmse.com/reference/effortobs-class.md)
object.

## Details

If
[`EmptyObject()`](https://msetool.openmse.com/reference/EmptyObject.md)
returns `TRUE` for `Effort`, the object is returned unchanged and no
population is performed.

Otherwise the following slots are populated in order:

- `CV`: expanded to a named `[nSim]` array.

- `Error`: generated as a lognormal draw from `CV` across all historical
  and projection years, producing a named `[nSim x nYear]` array. If
  `Error` is already a fully-formed array it is validated and dimension
  names are applied.

- `Bias`: expanded to a named `[nSim]` multiplicative bias array.
  Defaults to 1 (no bias) if unspecified.

## See also

[`PopulateObs()`](https://msetool.openmse.com/reference/PopulateObs.md),
[effortobs](https://msetool.openmse.com/reference/effortobs-class.md)
