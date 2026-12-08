# Calculate the BLow Reference Point

Computes `BLow`: the current spawning biomass at which it would take
`HZN` mean generation times to rebuild to `Bfrac x SBMSY` under zero
future catch. Stored in `Hist@Reference@BLow`.

## Usage

``` r
CalcBLow(Hist, HZN = 2, Bfrac = 0.5, silent = FALSE)
```

## Arguments

- Hist:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [om](https://msetool.openmse.com/reference/om-class.md) object. If an
  `om` is supplied it is first converted to a `hist` object.

- HZN:

  Numeric. Number of mean generation times (see
  [`CalcMGT()`](https://msetool.openmse.com/reference/CalcMGT.md))
  defining the rebuilding horizon. Default `2`.

- Bfrac:

  Numeric. Target spawning biomass as a fraction of `SBMSY` (see
  [`SBMSY()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)).
  Default `0.5`.

- silent:

  Logical. If `TRUE`, suppresses progress messages. Default `FALSE`.

## Value

The input [hist](https://msetool.openmse.com/reference/hist-class.md)
object with `Hist@Reference@BLow` populated.

## Details

For each simulation and stock, the current (last historical year)
numbers-at-age are scaled by a factor `k` and projected forward under
zero fishing effort for `round(HZN x MGT)` years. `k` is found via
[`stats::optimize()`](https://rdrr.io/r/stats/optimize.html) such that
the projected spawning biomass at the end of that horizon equals
`Bfrac x SBMSY`. `BLow` is `k` times the current spawning biomass.

Requires `Hist@Reference@MSY` (see
[`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md)) and
enough projection years in the operating model to cover the rebuilding
horizon for every simulation/stock; horizons exceeding the available
projection years are capped with a warning.

This is substantially more expensive than the other reference points in
[`CalcRefPoints()`](https://msetool.openmse.com/reference/CalcRefPoints.md)
(a full population projection plus a numerical search, repeated per
simulation and stock) and is not included by
[`CalcRefPoints()`](https://msetool.openmse.com/reference/CalcRefPoints.md)'s
default reference-point set.

## See also

[`CalcMGT()`](https://msetool.openmse.com/reference/CalcMGT.md),
[`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md),
[`CalcRefPoints()`](https://msetool.openmse.com/reference/CalcRefPoints.md),
[reference](https://msetool.openmse.com/reference/reference-class.md)

openMSE Technical Manual: [Reference
Points](https://docs.openmse.com/concept-ref-points.html),
[B_Low](https://docs.openmse.com/tech-reference-points.html#sec-tech-refpoints-blow)
