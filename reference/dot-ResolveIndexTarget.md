# Resolve the Target ("on target") Index Level

Uses the user-supplied `IndexTarget`, falling back to `Ref` from the
selected
[indicesdata](https://msetool.openmse.com/reference/indicesdata-class.md)
object(s). Any index still without a target uses its status at the last
historical year: the index over the historical years only, smoothed as
in the MP (`Smooth`, `ENPMult`) and averaged over the `RecentYears`
ending at the last historical year with a non-`NA` value.

## Usage

``` r
.ResolveIndexTarget(
  Ref,
  IndexTarget,
  Keep,
  IndexHist,
  LHInd,
  Smooth,
  ENPMult,
  RecentYears
)
```

## Arguments

- Ref:

  Numeric vector from `.SelectIndices()$Ref`.

- IndexTarget:

  User-supplied override; see
  [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md).

- Keep:

  Logical vector, one per selected index; `IndexFreq > 0`.

- IndexHist:

  `[sum(Keep) x nYear]` matrix from
  [`.ApplyIndexFrequency()`](https://msetool.openmse.com/reference/dot-ApplyIndexFrequency.md).

- LHInd:

  Column of `IndexHist` for the last historical year.

- Smooth, ENPMult, RecentYears:

  See
  [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md).

## Value

Numeric vector, length `sum(Keep)`.
