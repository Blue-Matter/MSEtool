# Unfished Spawning Production Per Recruit

Calculates the unfished spawning production per recruit (SPR0) — the
denominator of the spawning potential ratio — under equilibrium
conditions. SPR0 is computed as the element-wise ratio of unfished
spawning production
[`SP0()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
to unfished recruitment
[`R0()`](https://msetool.openmse.com/reference/SRR.md), with array
broadcasting handled by
[`ArrayDivide()`](https://msetool.openmse.com/reference/ArrayOperations.md).

## Usage

``` r
CalcSPR0(OM, silent = FALSE, ...)
```

## Arguments

- OM:

  A [stock](https://msetool.openmse.com/reference/stock-class.md),
  [om](https://msetool.openmse.com/reference/om-class.md), or
  [hist](https://msetool.openmse.com/reference/hist-class.md) object.
  For a [stock](https://msetool.openmse.com/reference/stock-class.md) or
  [om](https://msetool.openmse.com/reference/om-class.md) object, only
  the stock components are populated and used, so the OM does not need
  `Fleet`, `Obs`, or `Imp` objects. A
  [stock](https://msetool.openmse.com/reference/stock-class.md) object
  is placed in an OM created with
  [`OM()`](https://msetool.openmse.com/reference/OM.md), using the
  arguments in `...`. If a
  [hist](https://msetool.openmse.com/reference/hist-class.md) object is
  provided (the output of
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)), it
  is used directly.

  SPR0 uses only the spawning timing in `SRR` (`SpawnTimeFrac` and
  `SpawnLag`), so the `SRR` object may be left unspecified or partially
  specified: missing `Pars`, `R0`, and `SD` are not required.

- silent:

  Logical. If `TRUE`, suppresses progress messages during population.
  Default is `FALSE`.

- ...:

  Arguments passed to
  [`OM()`](https://msetool.openmse.com/reference/OM.md) when `OM` is a
  [stock](https://msetool.openmse.com/reference/stock-class.md) object,
  e.g., `nSim`, `nYear`, `pYear`, `CurrentYear`, and `Seasons`.

## Value

An array with dimensions `[Sim, Stock, Year]` containing the unfished
spawning production per recruit. The `Sim` dimension is collapsed by
[`ReduceDims()`](https://msetool.openmse.com/reference/ReduceDims.md)
when values are identical across simulations.

## See also

[`SP0()`](https://msetool.openmse.com/reference/RefPoint-accessors.md),
[`R0()`](https://msetool.openmse.com/reference/SRR.md),
[`ArrayDivide()`](https://msetool.openmse.com/reference/ArrayOperations.md)

openMSE Technical Manual: [Per-Recruit
Framework](https://docs.openmse.com/tech-reference-points.html#sec-tech-refpoints-perrecruit)
