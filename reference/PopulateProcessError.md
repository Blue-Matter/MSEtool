# Populate a Process Error Object

Populate a
[`ProcessError()`](https://msetool.openmse.com/reference/ProcessError.md)
object: structure `SD` and `AC` by simulation and age class, calculate
them from the historical deviations if they are not supplied, and
generate the deviations that are not supplied.

## Usage

``` r
PopulateProcessError(
  ProcessError,
  Ages,
  CurrentYear,
  Years,
  nSim = 48,
  seed = NULL,
  silent = FALSE,
  force = FALSE
)
```

## Arguments

- ProcessError:

  A
  [`ProcessError()`](https://msetool.openmse.com/reference/ProcessError.md)
  object to populate.

- Ages:

  An [`Ages()`](https://msetool.openmse.com/reference/Ages.md) object
  defining age classes.

- CurrentYear:

  Numeric. Last historical year of the operating model.

- Years:

  Numeric vector of model years (time steps).

- nSim:

  Integer. Number of simulation replicates.

- seed:

  Seed for the generated deviations.

- silent:

  Logical. If `TRUE`, suppress informational messages.

- force:

  Logical. If `TRUE`, force re-population even if the object digest is
  unchanged.

## Value

A populated
[`ProcessError()`](https://msetool.openmse.com/reference/ProcessError.md)
object. When `SD` is `0` for all age classes and no deviations are
supplied, `NDevHist` and `NDevProj` are `NULL` (no process error).

## See also

[`Populate()`](https://msetool.openmse.com/reference/Populate.md),
[`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md)

## Examples

``` r
pe <- PopulateProcessError(ProcessError(SD = 0.2), Ages = Ages(10),
                           CurrentYear = 2025, Years = 2000:2045, nSim = 4)
```
