# Convert Legacy OM Object to New om Class

Converts a legacy
[OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md)
object to the current
[om](https://msetool.openmse.com/reference/om-class.md), copying
attributes, updating year vectors, and optionally populating the object
via
[`PopulateOM()`](https://msetool.openmse.com/reference/PopulateOM.md).

## Usage

``` r
ConvertOM(
  OM,
  Author = "",
  CurrentYear = NULL,
  Seasons = 1,
  Populate = TRUE,
  silent = FALSE
)
```

## Arguments

- OM:

  An
  [OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md)
  object to convert.

- Author:

  Character. Author of the OM. Default `""`.

- CurrentYear:

  Numeric. Last historical calendar year. If `NULL` (default), taken
  from `OM@CurrentYr`; if that is less than 1000, defaults to the
  current system year.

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

## Details

The converted `om` reproduces the legacy schedules:

- Maturity uses the
  [`MaturityAtAge()`](https://msetool.openmse.com/reference/Maturity-Models.md)
  model. `A50` and `A50_95` are the ages at which mean length-at-age
  equals `L50` and `L95`, for each simulation and year. When
  `cpars$Mat_age` is supplied it is used directly.

- Effort control points in `EffYears` are placed in the same historical
  years as in the legacy `OM`.

- Relative selectivity and retention parameters (`OM@isRel = TRUE`) are
  multiplied by the sampled `L50` of each simulation.

- `Vmaxlen` and `Rmaxlen` are rescaled from selectivity at `Linf` to
  selectivity at the maximum length class, so the descending limb of
  dome-shaped curves is unchanged.

Effort is allocated across areas by the spatial targeting model
described in
[`Effort()`](https://msetool.openmse.com/reference/Effort.md);
`OM@Spat_targ` is not converted.

## See also

[`Convert()`](https://msetool.openmse.com/reference/Convert.md),
[`ConvertMOM()`](https://msetool.openmse.com/reference/ConvertMOM.md),
[`ConvertStock()`](https://msetool.openmse.com/reference/ConvertStock.md),
[`ConvertFleet()`](https://msetool.openmse.com/reference/ConvertFleet.md),
[`ConvertObs()`](https://msetool.openmse.com/reference/ConvertObs.md),
[`ConvertImp()`](https://msetool.openmse.com/reference/ConvertImp.md),
[`PopulateOM()`](https://msetool.openmse.com/reference/PopulateOM.md)

## Examples

``` r
# \donttest{
om_new <- ConvertOM(testOM)
#> → Converting object of class <OM> to class <om>
#> ✔ Populated OM [802ms]
# }
```
