# Initialize dynamic population state in Hist

Internal helper that constructs the initial age–area population
structure in a [`Hist()`](https://msetool.openmse.com/reference/Hist.md)
object by applying recruitment deviations to the equilibrium unfished
numbers-at-age (which already carry the spatial distribution). When
`Depletion@Misc$InitialAtAge` is supplied it is applied to the initial
numbers-at-age, which are then scaled to `Depletion@Initial`. Otherwise
`Depletion@Initial` is applied later by
[`.CalcInitialFishedEquilibrium()`](https://msetool.openmse.com/reference/dot-CalcInitialFishedEquilibrium.md).

## Usage

``` r
.CalcDynamicInitial(Hist, Unfished = FALSE)
```

## Arguments

- Hist:

  A [`Hist()`](https://msetool.openmse.com/reference/Hist.md) object
  with initialized unfished equilibrium state.

- Unfished:

  Logical. If `TRUE`, only the recruitment deviations are applied and
  the initial depletion is skipped. Used for the dynamic unfished
  conditions.

## Value

The modified [`Hist()`](https://msetool.openmse.com/reference/Hist.md)
object.
