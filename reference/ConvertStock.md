# Convert a Legacy Stock Object to the Current `stock` Class

Converts a legacy
[Stock-legacy](https://msetool.openmse.com/reference/Stock-legacy-class.md)
object to the current
[stock](https://msetool.openmse.com/reference/stock-class.md) by mapping
each component to its corresponding new S4 sub-object.

## Usage

``` r
ConvertStock(Stock, Seasons = 1, silent = FALSE)
```

## Arguments

- Stock:

  A
  [Stock-legacy](https://msetool.openmse.com/reference/Stock-legacy-class.md)
  object to convert. An
  [OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md)
  object with a legacy `Stock` slot is also accepted, in which case the
  `Stock` slot is extracted and converted.

- Seasons:

  Numeric. Number of seasons in a year. Default `1`.

- silent:

  Logical. If `TRUE`, suppresses progress messages. Default `FALSE`.

## Value

A [stock](https://msetool.openmse.com/reference/stock-class.md) object.

## Details

### Slot Mapping

The following legacy slots are mapped to their current equivalents:

|  |  |
|----|----|
| Legacy slot | New location |
| `Name`, `Common_Name`, `Species` | `stock@Name`, `@CommonName`, `@Species` |
| `maxage` | `Ages@MaxAge` (via [`Ages()`](https://msetool.openmse.com/reference/Ages.md), `MinAge = 0`) |
| `Linf`, `K`, `t0`, `Linfsd`, `Ksd`, `LenCV` | `Length@Pars`, `@CVatAge` |
| `a`, `b` | `Weight@Pars$alpha`, `@Pars$beta` |
| `M`, `Msd` | `NaturalMortality@Pars` |
| `L50`, `L50_95` | `Maturity@Pars`, `@Model = MaturityAtLength` |
| `ageM`, `age95` | `Maturity@Pars`, `@Model = MaturityAtAge` (used only when `L50` is absent) |
| `h` | `SRR@Pars$h` |
| `R0` | `SRR@R0` |
| `Perr` | `SRR@SD` |
| `AC` | `SRR@AC` |
| `SRrel` | `SRR@Model` (`1` → `"BevertonHolt"`, `2` → `"Ricker"`) |
| `Size_area_1` | `Spatial@RelativeSize` |
| `Prob_staying` | `Spatial@ProbStaying` |
| `Frac_area_1` | `Spatial@UnfishedDist` |
| `D` | `Depletion@Final`, `@Reference = "SB0"` |

### Maturity Priority

When both length-based (`L50`, `L50_95`) and age-based (`ageM`, `age95`)
maturity parameters are present, the length-based parameters take
priority and `Model` is set to
[MaturityAtLength](https://msetool.openmse.com/reference/Maturity-Models.md).
Age-based parameters are used only when `L50` is absent or `NULL`.

### Spatial Structure

If all three spatial parameters (`Size_area_1`, `Prob_staying`,
`Frac_area_1`) equal `0.5`, an empty
[spatial](https://msetool.openmse.com/reference/spatial-class.md) object
is returned. This is treated by the model as a single well-mixed area
with no spatial structure.

## See also

[`Convert()`](https://msetool.openmse.com/reference/Convert.md),
[`ConvertOM()`](https://msetool.openmse.com/reference/ConvertOM.md),
[`ConvertMOM()`](https://msetool.openmse.com/reference/ConvertMOM.md),
[`ConvertFleet()`](https://msetool.openmse.com/reference/ConvertFleet.md),
[`ConvertObs()`](https://msetool.openmse.com/reference/ConvertObs.md),
[`ConvertImp()`](https://msetool.openmse.com/reference/ConvertImp.md)

## Examples

``` r
stock_new <- ConvertStock(Herring)
#> → Converting object of class <Stock> to class <stock>
```
