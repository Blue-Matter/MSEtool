# Stock and Fleet Model Component Accessors

Access and replace the slots of the stock and fleet model components:
[ages](https://msetool.openmse.com/reference/ages-class.md),
[length](https://msetool.openmse.com/reference/length-class.md),
[weight](https://msetool.openmse.com/reference/weight-class.md),
[maturity](https://msetool.openmse.com/reference/maturity-class.md),
[fecundity](https://msetool.openmse.com/reference/fecundity-class.md),
[naturalmortality](https://msetool.openmse.com/reference/naturalmortality-class.md),
[srr](https://msetool.openmse.com/reference/srr-class.md),
[selectivity](https://msetool.openmse.com/reference/selectivity-class.md),
[retention](https://msetool.openmse.com/reference/retention-class.md),
and
[discardmortality](https://msetool.openmse.com/reference/discardmortality-class.md).
Functions work on any S4 object that contains the corresponding slot.

## Usage

``` r
Classes(x)

Classes(x) <- value

CVatAge(x)

CVatAge(x) <- value

Dist(x)

Dist(x) <- value

MeanAtAge(x)

MeanAtAge(x) <- value

MeanAtLength(x)

MeanAtLength(x) <- value

MeanAtWeight(x)

MeanAtWeight(x) <- value

Model(x)

Model(x) <- value

Pars(x)

Pars(x) <- value

Random(x)

SD(x)

SD(x) <- value

Timing(x)

TruncSD(x)

TruncSD(x) <- value

Units(x)

Units(x) <- value

Random(x) <- value

Timing(x) <- value
```

## Arguments

- x:

  An S4 object with the corresponding slot.

- value:

  The value to assign to the slot.

## Value

- Accessor functions return the value stored in the named slot of `x`.

- Replacement functions return `x` with the named slot updated to
  `value`.

## Details

|  |  |
|----|----|
| Function | Slot of |
| `Pars()`, `Model()` | all model components except `ages` and `discardmortality` |
| `Units()` | `ages`, `length`, `weight`, `fecundity`, `naturalmortality`, `srr`; also observation and data components |
| `Classes()` | all model components except `srr`; also [compdata](https://msetool.openmse.com/reference/compdata-class.md); for a [stock](https://msetool.openmse.com/reference/stock-class.md) object returns `Ages@Classes` |
| `MeanAtAge()` | all model components except `ages` and `srr` |
| `MeanAtLength()` | all model components except `ages`, `length`, and `srr` |
| `MeanAtWeight()` | `maturity`, `selectivity`, `retention` |
| `CVatAge()`, `Dist()` | `length`, `weight` |
| `Random()` | `length`, `weight`, `naturalmortality` |
| `Timing()` | `length`, `weight`, `fecundity`; also [indicesdata](https://msetool.openmse.com/reference/indicesdata-class.md) |
| `TruncSD()` | `length`, `weight`, `srr`; also [indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md) |
| `SD()` | `srr`; also [impslot](https://msetool.openmse.com/reference/impslot-class.md) |

## See also

Other slot-accessors:
[`Data-accessors`](https://msetool.openmse.com/reference/Data-accessors.md),
[`Dimensions`](https://msetool.openmse.com/reference/Dimensions.md),
[`Metadata`](https://msetool.openmse.com/reference/Metadata.md),
[`Names`](https://msetool.openmse.com/reference/Names.md),
[`Obs-accessors`](https://msetool.openmse.com/reference/Obs-accessors.md),
[`PM-accessors`](https://msetool.openmse.com/reference/PM-accessors.md),
[`RefPoint-accessors`](https://msetool.openmse.com/reference/RefPoint-accessors.md)

## Examples

``` r
len <- Length(Pars = list(Linf = 80, K = 0.2, t0 = -0.5))
Pars(len)
#> $Linf
#> [1] 80
#> 
#> $K
#> [1] 0.2
#> 
#> $t0
#> [1] -0.5
#> 
Model(len)
#> [1] "vonBert"
Units(len) <- "cm"
```
