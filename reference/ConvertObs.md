# Convert a Legacy Obs Object to the Current `obs` Class

Converts a legacy
[Obs-legacy](https://msetool.openmse.com/reference/Obs-legacy-class.md)
object to the current
[obs](https://msetool.openmse.com/reference/obs-class.md) by mapping
observation error parameters to their corresponding sub-object slots.

## Usage

``` r
ConvertObs(Obs, silent = FALSE)
```

## Arguments

- Obs:

  An
  [Obs-legacy](https://msetool.openmse.com/reference/Obs-legacy-class.md)
  object to convert. An
  [om](https://msetool.openmse.com/reference/om-class.md) object with a
  legacy `Obs` slot is also accepted, in which case the `Obs` slot is
  extracted and converted.

- silent:

  Logical. If `TRUE`, suppresses progress messages. Default `FALSE`.

## Value

An [obs](https://msetool.openmse.com/reference/obs-class.md) object.

## Details

### Slot Mapping

The following legacy slots are mapped to their current equivalents:

|              |                                     |
|--------------|-------------------------------------|
| Legacy slot  | New slot                            |
| `Eobs`       | `Effort@CV`                         |
| `Ebiascv`    | `Effort@Bias`                       |
| `Cobs`       | `Landings@CV` and `Discards@CV`     |
| `Cbiascv`    | `Landings@Bias` and `Discards@Bias` |
| `Iobs`       | `CPUE@CV` and `Survey@CV`           |
| `Irefbiascv` | `CPUE@Ref` and `Survey@Ref`         |

Note that `Discards@CV` and `Discards@Bias` are set to the same values
as `Landings` (`Cobs` and `Cbiascv`) because legacy objects do not
distinguish between landings and discards observation error.

The legacy bias CVs of life history and selectivity become the `Bias` of
the named parameter in
[`LifeHistoryObs()`](https://msetool.openmse.com/reference/LifeHistoryObs.md)
and
[`ExploitationObs()`](https://msetool.openmse.com/reference/ExploitationObs.md).
A legacy bias CV is the CV of the lognormal from which one bias per
simulation is drawn, which is how a scalar `Bias` is interpreted:

|  |  |
|----|----|
| Legacy slot | New slot |
| `Linfbiascv`, `Kbiascv`, `t0biascv` | `LifeHistory@Length`, `Bias` of `Linf`, `K`, `t0` |
| (none) | `LifeHistory@Weight`, observed without error |
| `Mbiascv` | `LifeHistory@NaturalMortality`, `Bias` of `M` |
| `LenMbiascv` | `LifeHistory@Maturity`, `Bias` of `L50` |
| `hbiascv`, `sigmaRbiascv` | `LifeHistory@SRR`, `Bias` of `h` and `SD` |
| `Dbiascv` | `LifeHistory@Depletion`, `Bias` of `Final` |
| `LFCbiascv`, `LFSbiascv` | `Exploitation@Selectivity`, `Bias` of `L5` and `LFS` |

A component whose legacy bias CVs are missing or zero is observed
without error.

### Slots Not Converted

The following legacy slots do not have a corresponding slot in the
current [obs](https://msetool.openmse.com/reference/obs-class.md) and
are dropped:

- Reference point bias CVs: `FMSY_Mbiascv`, `BMSY_B0biascv`,
  `Crefbiascv`, `Brefbiascv`. The MSY reference points in simulated data
  are reported without error.

## See also

[`Convert()`](https://msetool.openmse.com/reference/Convert.md),
[`ConvertOM()`](https://msetool.openmse.com/reference/ConvertOM.md),
[`ConvertMOM()`](https://msetool.openmse.com/reference/ConvertMOM.md),
[`ConvertImp()`](https://msetool.openmse.com/reference/ConvertImp.md)
for related legacy conversion functions.

## Examples

``` r
obs_new <- ConvertObs(Generic_Obs)
#> → Converting object of class <Obs> to class <obs>
```
