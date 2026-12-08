# Convert Legacy MOM Object to New om Class

Converts a legacy
[MOM-legacy](https://msetool.openmse.com/reference/MOM-legacy-class.md)
object to the current
[om](https://msetool.openmse.com/reference/om-class.md), copying
attributes, updating year vectors, and optionally populating the object
via
[`PopulateOM()`](https://msetool.openmse.com/reference/PopulateOM.md).

## Usage

``` r
ConvertMOM(
  MOM,
  Author = "",
  CurrentYear = NULL,
  Seasons = 1,
  Populate = TRUE,
  silent = FALSE
)
```

## Arguments

- MOM:

  A
  [MOM-legacy](https://msetool.openmse.com/reference/MOM-legacy-class.md)
  object to convert.

- Author:

  Character. Author of the OM. Default `""`.

- CurrentYear:

  Numeric. Last historical calendar year. If `NULL` (default), taken
  from `MOM@Fleets[[1]][[1]]@CurrentYr`; if that is less than 1000,
  defaults to the current system year.

- Seasons:

  Integer. Number of seasons per year. Default `1`.

- Populate:

  Logical. If `TRUE` (default), calls
  [`PopulateOM()`](https://msetool.openmse.com/reference/PopulateOM.md)
  on the converted object.

- silent:

  Logical. If `TRUE`, suppresses progress messages. Default `FALSE`.

## Value

An [om](https://msetool.openmse.com/reference/om-class.md) object.

## See also

[`Convert()`](https://msetool.openmse.com/reference/Convert.md),
[`ConvertOM()`](https://msetool.openmse.com/reference/ConvertOM.md),
[`ConvertStock()`](https://msetool.openmse.com/reference/ConvertStock.md),
[`ConvertFleet()`](https://msetool.openmse.com/reference/ConvertFleet.md),
[`ConvertObs()`](https://msetool.openmse.com/reference/ConvertObs.md),
[`ConvertImp()`](https://msetool.openmse.com/reference/ConvertImp.md),
[`PopulateOM()`](https://msetool.openmse.com/reference/PopulateOM.md)

## Examples

``` r
# \donttest{
om_new <- ConvertMOM(Albacore_TwoFleet)
#> → Converting object of class <MOM> to class <om>
#> ✔ Populated OM [1.9s]
# }
```
