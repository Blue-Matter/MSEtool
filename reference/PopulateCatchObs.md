# Populate Catch Observation Error

Populate a
[catchobs](https://msetool.openmse.com/reference/catchobs-class.md)
object by expanding CV, generating stochastic error arrays, applying
multiplicative bias, and generating a stochastic reference level, all
across simulation replicates and years.

## Usage

``` r
PopulateCatchObs(Catch, nSim, HistYears, ProjYears)
```

## Arguments

- Catch:

  A [catchobs](https://msetool.openmse.com/reference/catchobs-class.md)
  object. Used for both landed catch (`Obs@Landings`) and discarded
  catch (`Obs@Discards`).

- nSim:

  Integer. Number of simulation replicates.

- HistYears:

  Integer vector. Calendar years of the historical period.

- ProjYears:

  Integer vector. Calendar years of the projection period.

## Value

A populated
[catchobs](https://msetool.openmse.com/reference/catchobs-class.md)
object.

## Details

If
[`EmptyObject()`](https://msetool.openmse.com/reference/EmptyObject.md)
returns `TRUE` for `Catch`, the object is returned unchanged and no
population is performed.

## See also

[`PopulateObs()`](https://msetool.openmse.com/reference/PopulateObs.md),
[catchobs](https://msetool.openmse.com/reference/catchobs-class.md)
