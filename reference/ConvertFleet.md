# Convert a Legacy Fleet Object to the Current `fleet` Class

Converts a legacy
[Fleet-legacy](https://msetool.openmse.com/reference/Fleet-legacy-class.md)
object to the current
[fleet](https://msetool.openmse.com/reference/fleet-class.md) by mapping
each component to its corresponding new S4 sub-object.

## Usage

``` r
ConvertFleet(Fleet, silent = FALSE)
```

## Arguments

- Fleet:

  A
  [Fleet-legacy](https://msetool.openmse.com/reference/Fleet-legacy-class.md)
  object to convert. An
  [OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md)
  object with a legacy `Fleet` slot is also accepted, in which case the
  `Fleet` slot is extracted and converted.

- silent:

  Logical. If `TRUE`, suppresses progress messages. Default `FALSE`.

## Value

A [fleet](https://msetool.openmse.com/reference/fleet-class.md) object.

## Details

### Slot Mapping

The following legacy slots are mapped to their current equivalents:

|  |  |
|----|----|
| Legacy slot | New location |
| `Name` | `fleet@Name` |
| `EffYears`, `EffLower`, `EffUpper`, `Esd` | `Effort@Effort` (data frame) |
| `qcv`, `qinc` | `Catchability@qCV`, `@qInc` |
| `L5`, `LFS`, `Vmaxlen` | `Selectivity@Pars`, `@Model = DoubleNormal` |
| `LR5`, `LFR`, `Rmaxlen` | `Retention@Pars`, `@Model = DoubleNormalRetention` |
| `Spat_targ` | `Effort@Targeting` |

### Effort

Historical effort is constructed as a data frame with columns `Year`,
`Lower`, `Upper`, and `CV`, passed to
[`Effort()`](https://msetool.openmse.com/reference/Effort.md). The
legacy `Esd` slot contains a two-element vector of lower and upper
bounds for a uniform distribution of effort variability. Only `Esd[1]`
is currently used as a scalar CV; `Esd[2]` is silently dropped.

`Spat_targ` maps to `Effort@Targeting`, sampled per simulation from its
bounds. `Effort@ReleaseValue` is set to `1`, so effort is attracted by
the biomass the fleet selects, retained or not.

### Selectivity

`L5`, `LFS`, and `Vmaxlen` map to the
[`DoubleNormal()`](https://msetool.openmse.com/reference/Selectivity-Models.md)
double-normal selectivity-at-length model. `Vmaxlen < 1` produces a
dome-shaped selectivity curve. See
[`SelectivityModels()`](https://msetool.openmse.com/reference/Selectivity-Models.md)
for the full set of available selectivity models.

### Retention

`LR5`, `LFR`, and `Rmaxlen` map to the
[`DoubleNormalRetention()`](https://msetool.openmse.com/reference/Retention-Models.md)
double-normal retention-at-length model. `Rmaxlen < 1` produces a
dome-shaped retention curve. See
[`RetentionModels()`](https://msetool.openmse.com/reference/Retention-Models.md)
for the full set of available retention models.

### Slots Not Converted

The following slots have no equivalent in the legacy
[Fleet-legacy](https://msetool.openmse.com/reference/Fleet-legacy-class.md)
and retain their default values in the converted object:

- `DiscardMortality`: new functionality; no legacy equivalent.

- `Closure`: new functionality; no legacy equivalent.

- `WeightFleetRetained`/`WeightFleetSelected`: new functionality; no
  legacy equivalent.

## See also

[`Convert()`](https://msetool.openmse.com/reference/Convert.md),
[`ConvertOM()`](https://msetool.openmse.com/reference/ConvertOM.md),
[`ConvertMOM()`](https://msetool.openmse.com/reference/ConvertMOM.md),
[`ConvertStock()`](https://msetool.openmse.com/reference/ConvertStock.md),
[`ConvertObs()`](https://msetool.openmse.com/reference/ConvertObs.md),
[`ConvertImp()`](https://msetool.openmse.com/reference/ConvertImp.md),
[`Effort()`](https://msetool.openmse.com/reference/Effort.md),
[`Catchability()`](https://msetool.openmse.com/reference/Catchability.md),
[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md),
[`Retention()`](https://msetool.openmse.com/reference/Retention.md),
[`SelectivityModels()`](https://msetool.openmse.com/reference/Selectivity-Models.md),
[`RetentionModels()`](https://msetool.openmse.com/reference/Retention-Models.md)

## Examples

``` r
fleet_new <- ConvertFleet(Generic_Fleet)
#> → Converting object of class <Fleet> to class <fleet>
```
