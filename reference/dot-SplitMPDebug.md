# Split Debug Records off the Advice of One Simulation

Removes the `Debug` attribute that
[`.CalcAdviceSimMP()`](https://msetool.openmse.com/reference/dot-CalcAdviceSimMP.md)
and
[`.CalcAdviceSimMMP()`](https://msetool.openmse.com/reference/dot-CalcAdviceSimMMP.md)
attach to failed MP calls, so the advice stored in `Proj@Misc$MPAdvice`
does not keep copies of the `Data` objects.

## Usage

``` r
.SplitMPDebug(AdviceList)
```

## Arguments

- AdviceList:

  Named list of `Advice` objects and failures for one simulation, or a
  `try-error` for the whole simulation.

## Value

A list with `Value` (`AdviceList` without the attributes) and `Debug` (a
named list of debug records keyed by stock/complex name, or by `.Sim`
for a failure of the whole simulation).
