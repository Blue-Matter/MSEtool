# Calculate Absolute Equilibrium Quantities

For a given vector of apical fishing mortality values, computes absolute
equilibrium abundance and yield by combining per-recruit calculations
with stock-recruitment relationship scaling. Results span all complexes
defined in the operating model.

## Usage

``` r
CalcEquilibrium(OM, apicalF = NULL, Years = NULL, Complex = NULL)
```

## Arguments

- OM:

  An [om](https://msetool.openmse.com/reference/om-class.md) or
  [hist](https://msetool.openmse.com/reference/hist-class.md) object. If
  a [hist](https://msetool.openmse.com/reference/hist-class.md) object
  is supplied, `Hist@OM` is used.

- apicalF:

  Numeric vector of apical fishing mortality values at which equilibrium
  quantities are evaluated. If `NULL` (default), a log-spaced sequence
  of 50 values is generated automatically.

- Years:

  Numeric years for which equilibrium quantities are evaluated.
  Biological and fishery parameters are subset to this year. Must match
  years in `Years(OM)`. If `NULL` (default), the final historical year
  is used.

- Complex:

  Character vector of complex names to evaluate. If `NULL` (default),
  all complexes are evaluated.

## Value

An
[equilibrium](https://msetool.openmse.com/reference/equilibrium-class.md)
object containing absolute equilibrium numbers, biomass, spawning
biomass, spawning production, removals, and landings evaluated at each
value of `apicalF`, with results reported per stock.

## Details

### Default apicalF grid

When `apicalF = NULL`, a log-spaced sequence of 30 values is generated
automatically, spanning from `0.01 × max(M)` to `2 × max(M)` with zero
prepended, where `max(M)` is the maximum natural mortality across all
stocks.

Log-spacing is used because population dynamics are approximately linear
in log(F): yield and biomass change rapidly at low F relative to M but
become increasingly insensitive at high F, so equal spacing on the log
scale concentrates resolution where the equilibrium curve is most
informative.

Supply an explicit vector to override, for example
`apicalF = seq(0, 2, by = 0.01)`.

### Complexes

Per-recruit and equilibrium quantities are calculated separately for
each complex, with `apicalF` defined as the maximum fishing mortality
across all stocks within the complex.

### Single year

Unlike
[`CalcPerRecruit()`](https://msetool.openmse.com/reference/CalcPerRecruit.md),
this function accepts only a single `Year` value. For multi-year
equilibrium curves, call the function separately for each year.

## See also

[`CalcPerRecruit()`](https://msetool.openmse.com/reference/CalcPerRecruit.md),
[`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md),
[equilibrium](https://msetool.openmse.com/reference/equilibrium-class.md)

openMSE Technical Manual: [Reference
Points](https://docs.openmse.com/concept-ref-points.html), [Equilibrium
Recruitment](https://docs.openmse.com/tech-reference-points.html#sec-tech-refpoints-rec)
