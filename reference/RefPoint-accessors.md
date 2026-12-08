# Reference Point Accessors

Extract the MSY, per-recruit, replacement-line, and unfished reference
points from a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object.

## Usage

``` r
MSYRefs(Hist)

MSY(Hist)

FMSY(Hist)

FMSY(Hist) <- value

BMSY(Hist)

BMSY(Hist) <- value

SBMSY(Hist)

SBMSY(Hist) <- value

SPMSY(Hist)

SPMSY(Hist) <- value

SPRMSY(Hist)

SPRMSY(Hist) <- value

MSYLandings(Hist)

MSYLandings(Hist) <- value

MSYDiscards(Hist)

MSYDiscards(Hist) <- value

F01(Hist)

FMax(Hist)

FSPR(Hist)

FMed(Hist)

FCrash(Hist)

SPRcrash(Hist)

BLow(Hist)

SPR0(Hist)

MGT(Hist)

B0(Hist, type = c("Equilibrium", "Dynamic"), Reduce = TRUE, Fill = TRUE)

SB0(Hist, type = c("Equilibrium", "Dynamic"), Reduce = TRUE, Fill = TRUE)

SP0(Hist, type = c("Equilibrium", "Dynamic"), Reduce = TRUE, Fill = TRUE)

N0(Hist, type = c("Equilibrium", "Dynamic"), Reduce = TRUE, Fill = TRUE)
```

## Arguments

- Hist:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) object
  (the output of
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)) or
  an [mse](https://msetool.openmse.com/reference/mse-class.md) object
  (the output of
  [`Project()`](https://msetool.openmse.com/reference/Project.md)). The
  MSY and per-recruit accessors also accept a
  [reference](https://msetool.openmse.com/reference/reference-class.md)
  object, e.g. `Reference(Hist) |> FMSY()`, and the MSY accessors a
  [refpointsMSY](https://msetool.openmse.com/reference/refpointsMSY-class.md)
  or
  [referencedata](https://msetool.openmse.com/reference/referencedata-class.md)
  object.

- value:

  The value to assign to the slot of a
  [refpointsMSY](https://msetool.openmse.com/reference/refpointsMSY-class.md)
  or
  [referencedata](https://msetool.openmse.com/reference/referencedata-class.md)
  object, e.g. `Data@Reference`.

- type:

  Character. One of `'Equilibrium'` or `'Dynamic'`; partial matching is
  supported.

  - `'Equilibrium'`: unfished values assuming equilibrium conditions —
    no recruitment deviations, and the life-history parameters of each
    year held constant. Calculated for each year (historical and
    projection) in which those parameters change.

  - `'Dynamic'`: unfished values calculated by running the full
    population dynamics model with no fishing, including recruitment
    deviations and any time-varying parameters, over the historical and
    projection years. The projection-year values are the same for all
    management procedures.

- Reduce:

  Logical. If `TRUE` (default), calls
  [`ReduceDims()`](https://msetool.openmse.com/reference/ReduceDims.md)
  to collapse any `Sim`, `Year`, or `Age` dimensions where values are
  identical across that dimension, reducing array size. If `FALSE`, the
  slot contents are returned as-is with all dimensions intact.

- Fill:

  Logical. Equilibrium unfished values only. The values are stored for
  the years in which their inputs change (see
  [`RefChangeYears()`](https://msetool.openmse.com/reference/RefChangeYears.md)).
  If `TRUE` (default), they are filled to every historical and
  projection year (each year takes the value of the most recent stored
  year). If `FALSE`, only the stored years are returned.

## Value

- The MSY accessors return a numeric array with dimensions
  `Sim x Stock x Year`, except `FMSY()` which returns
  `Sim x Complex x Year`. `MSYRefs()` and `MSY()` return a
  [refpointsMSY](https://msetool.openmse.com/reference/refpointsMSY-class.md)
  object.

- The per-recruit accessors return a numeric array with dimensions
  `Sim x Stock x Year` (`FSPR()` additionally has a `Target` dimension).
  For `F01()` and `FMax()` the `Stock` dimension is labelled by complex
  name.

- `B0()`, `SB0()`, and `SP0()` return an array with dimensions
  `[Sim, Stock, Year]`, and `N0()` a named list with one element per
  stock, each an array with dimensions `[Sim, Age, Year]`. The `Sim` and
  `Year` dimensions are collapsed by
  [`ReduceDims()`](https://msetool.openmse.com/reference/ReduceDims.md)
  when `Reduce = TRUE` and values do not vary across those dimensions.

- The MSY and per-recruit accessors return `NULL` when the slot has not
  been populated.

- Replacement functions return `Hist` with the slot updated to `value`.

## Details

### MSY Reference Points

Calculated by
[`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md) and
stored in `Hist@Reference@MSY`.

- `MSYRefs()`, `MSY()`: the full
  [refpointsMSY](https://msetool.openmse.com/reference/refpointsMSY-class.md)
  object.

- `FMSY()`: apical fishing mortality at MSY, defined at the complex
  level.

- `BMSY()`: total biomass at MSY.

- `SBMSY()`: spawning biomass at MSY.

- `SPMSY()`: spawning production at MSY.

- `SPRMSY()`: spawning potential ratio at MSY.

- `MSYLandings()`: landed catch at MSY.

- `MSYDiscards()`: dead discards at MSY.

The replacement functions (e.g. `FMSY<-`) set the reference points of a
[refpointsMSY](https://msetool.openmse.com/reference/refpointsMSY-class.md)
or
[referencedata](https://msetool.openmse.com/reference/referencedata-class.md)
object, such as the `Reference` slot of a
[data](https://msetool.openmse.com/reference/data-class.md) object. The
reference points of a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object are
calculated by
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) and
cannot be replaced.

### Per-Recruit and Replacement-Line Reference Points

Calculated by
[`CalcRefPoints()`](https://msetool.openmse.com/reference/CalcRefPoints.md)
and stored in `Hist@Reference`.

- `F01()`: apical F at 10% of the complex's yield-per-recruit slope at
  the origin.

- `FMax()`: apical F maximising the complex's yield-per-recruit.

- `FSPR()`: apical F at each requested SPR target.

- `FMed()`: apical F at the median historical replacement line.

- `FCrash()`: apical F at which the stock can no longer replace itself.

- `SPRcrash()`: spawning potential ratio at `FCrash()`.

- `BLow()`: spawning biomass rebuilding threshold (see
  [`CalcBLow()`](https://msetool.openmse.com/reference/CalcBLow.md)).
  Only populated when computed explicitly, since it is substantially
  more expensive than the other reference points here.

- `SPR0()`: unfished spawning potential ratio (spawning production per
  recruit).

- `MGT()`: mean generation time (see
  [`CalcMGT()`](https://msetool.openmse.com/reference/CalcMGT.md)).

[`Landings()`](https://msetool.openmse.com/reference/catch_timeseries.md)
and
[`Removals()`](https://msetool.openmse.com/reference/catch_timeseries.md)
return the `Landings` and `Removals` slots of a
[reference](https://msetool.openmse.com/reference/reference-class.md)
object.

### Unfished Reference Points

Stored in `Hist@Unfished`.

- `B0()`: total biomass.

- `SB0()`: spawning biomass.

- `SP0()`: spawning production.

- `N0()`: numbers-at-age.

## See also

[`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md),
[`CalcRefPoints()`](https://msetool.openmse.com/reference/CalcRefPoints.md),
[`CalcBLow()`](https://msetool.openmse.com/reference/CalcBLow.md),
[reference](https://msetool.openmse.com/reference/reference-class.md),
[refpointsMSY](https://msetool.openmse.com/reference/refpointsMSY-class.md),
[unfished](https://msetool.openmse.com/reference/unfished-class.md)

openMSE Technical Manual: [Reference
Points](https://docs.openmse.com/concept-ref-points.html), [Reference
Points (technical)](https://docs.openmse.com/tech-reference-points.html)

Other slot-accessors:
[`Data-accessors`](https://msetool.openmse.com/reference/Data-accessors.md),
[`Dimensions`](https://msetool.openmse.com/reference/Dimensions.md),
[`Metadata`](https://msetool.openmse.com/reference/Metadata.md),
[`Model-accessors`](https://msetool.openmse.com/reference/Model-accessors.md),
[`Names`](https://msetool.openmse.com/reference/Names.md),
[`Obs-accessors`](https://msetool.openmse.com/reference/Obs-accessors.md),
[`PM-accessors`](https://msetool.openmse.com/reference/PM-accessors.md)
