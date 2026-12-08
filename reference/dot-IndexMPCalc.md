# Calculations of `IndexRate()` and `IndexTarget()`

Calculations of
[`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md) and
[`IndexTarget()`](https://msetool.openmse.com/reference/IndexMPs.md)

## Usage

``` r
.IndexMPCalc(
  Type,
  Data,
  Indices,
  IndexSource,
  IndexFreq,
  IndexWeight,
  CalibYears,
  Smooth,
  ENPMult,
  RecentYears,
  TrendYears,
  TrendHorizon,
  IndexFactor,
  IndexTarget,
  HCRControlPointsIndex,
  HCRControlPointsRate,
  Responsiveness,
  DeltaDown,
  DeltaUp,
  TACRange,
  TACType,
  IndexSeasons,
  tunepar
)
```

## Arguments

- Type:

  `'Rate'`
  ([`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md))
  or `'Target'`
  ([`IndexTarget()`](https://msetool.openmse.com/reference/IndexMPs.md)).

- Data, Indices, IndexSource, IndexFreq, IndexWeight, CalibYears,
  Smooth, ENPMult, RecentYears, TrendYears, TrendHorizon, IndexFactor,
  IndexTarget, HCRControlPointsIndex, HCRControlPointsRate,
  Responsiveness, DeltaDown, DeltaUp, TACRange, TACType, IndexSeasons,
  tunepar:

  See
  [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md).

## Value

A list with the stock-wide `TAC` (before allocation), the annual `Data`,
and the intermediate values used by
[`.PlotIndexMP()`](https://msetool.openmse.com/reference/dot-PlotIndexMP.md).
