# Observation Error Accessors

Access and replace the observation-error settings shared by the
observation model components:
[catchobs](https://msetool.openmse.com/reference/catchobs-class.md),
[effortobs](https://msetool.openmse.com/reference/effortobs-class.md),
[indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md),
and [compobs](https://msetool.openmse.com/reference/compobs-class.md).
Functions work on any S4 object that contains the corresponding slot.
Settings specific to one component are documented with its constructor:
[`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md)
and [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md).

## Usage

``` r
AC(x)

AC(x) <- value

Bias(x)

Bias(x) <- value

CV(x)

CV(x) <- value

DataCV(x)

DataCV(x) <- value

Error(x)

Error(x) <- value

MaxGap(x)

MaxGap(x) <- value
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
| `Bias()` | `catchobs`, `effortobs` |
| `CV()` | `catchobs`, `effortobs`, `indicesobs`; also the data components |
| `DataCV()` | `catchobs`, `effortobs`, `indicesobs` |
| `Error()` | `catchobs`, `effortobs`, `indicesobs`; also [impslot](https://msetool.openmse.com/reference/impslot-class.md) |
| `AC()` | `indicesobs`; also [srr](https://msetool.openmse.com/reference/srr-class.md) and [stocktargeting](https://msetool.openmse.com/reference/stocktargeting-class.md) |
| `MaxGap()` | `indicesobs`, `compobs` |

`CV` is the observation-error CV used to simulate the data. `DataCV` is
the CV reported with the simulated data in the `CV` slot of the
[data](https://msetool.openmse.com/reference/data-class.md) components,
which MPs can use. Where `DataCV` is `NULL`, the reported CV is:

- historical years: the real data CV, otherwise `SimControl(DataCV)`;

- projection years: the CV supplied for that year in `OM@Data`;
  otherwise, for a series with real historical data, the `CV` of each
  simulation (conditioned on the real data unless supplied), and for a
  simulated series `SimControl(DataCV)`.

## See also

[`Obs()`](https://msetool.openmse.com/reference/Obs.md),
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md),
[`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md),
[`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md),
[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md)

Other slot-accessors:
[`Data-accessors`](https://msetool.openmse.com/reference/Data-accessors.md),
[`Dimensions`](https://msetool.openmse.com/reference/Dimensions.md),
[`Metadata`](https://msetool.openmse.com/reference/Metadata.md),
[`Model-accessors`](https://msetool.openmse.com/reference/Model-accessors.md),
[`Names`](https://msetool.openmse.com/reference/Names.md),
[`PM-accessors`](https://msetool.openmse.com/reference/PM-accessors.md),
[`RefPoint-accessors`](https://msetool.openmse.com/reference/RefPoint-accessors.md)

## Examples

``` r
obs <- CatchObs()
CV(obs) <- 0.2
CV(obs)
#> [1] 0.2
```
