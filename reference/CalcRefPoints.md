# Calculate Per-Recruit and Replacement-Line Reference Points

Computes `F0.1`, `Fmax`, `Fx%SPR`, `Fmed`, `Fcrash`, and `SPRcrash`
biological reference points and stores them in `Hist@Reference`.

## Usage

``` r
CalcRefPoints(
  Hist,
  Years = NULL,
  SPRTarget = c(0.3, 0.4, 0.5),
  type = c("Removals", "Landings"),
  nF = 100,
  BLow = FALSE,
  HZN = 2,
  Bfrac = 0.5,
  silent = FALSE
)
```

## Arguments

- Hist:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [om](https://msetool.openmse.com/reference/om-class.md) object. If an
  `om` is supplied it is first converted to a `hist` object.

- Years:

  Integer vector of years for which reference points are evaluated. If
  `NULL` (default), the final historical year is used.

- SPRTarget:

  Numeric vector of SPR targets (e.g. `0.4` for F40%) at which to
  evaluate `Fx%SPR`. Default `c(0.3, 0.4, 0.5)`.

- type:

  Character. Whether yield-per-recruit is defined in terms of total
  removals or landings only. One of `'Removals'` (default) or
  `'Landings'`.

- nF:

  Integer. Number of apical F values in the log-spaced search grid
  spanning `0` to `Hist@OM@maxF`. Default `100`.

- BLow:

  Logical. Also calculate the `BLow` reference point (see
  [`CalcBLow()`](https://msetool.openmse.com/reference/CalcBLow.md))?
  Default `FALSE`. Substantially more expensive than the other reference
  points here – a full population projection plus a numerical search,
  repeated per simulation and stock – so it is kept as a separate opt-in
  rather than bundled into the default set.

- HZN, Bfrac:

  Passed to
  [`CalcBLow()`](https://msetool.openmse.com/reference/CalcBLow.md) when
  `BLow = TRUE`.

- silent:

  Logical. If `TRUE`, suppresses progress messages. Default `FALSE`.

## Value

The input [hist](https://msetool.openmse.com/reference/hist-class.md)
object with `Hist@Reference@F01`, `@FMax`, `@FSPR`, `@FMed`, `@FCrash`,
`@SPRcrash`, and (if `BLow = TRUE`) `@BLow` populated.

## Details

All reference points except `BLow` are evaluated on the same per-recruit
apical-F grid via
[`CalcPerRecruit()`](https://msetool.openmse.com/reference/CalcPerRecruit.md),
reusing a single evaluation rather than re-optimizing per reference
point.

- `F0.1`: apical F at which the slope of the complex's yield-per-recruit
  curve is 10% of the slope at the origin.

- `Fmax`: apical F maximising the complex's yield-per-recruit. `NA` when
  yield-per-recruit has no maximum below `OM@maxF`, e.g. for asymptotic
  selectivity.

  `F0.1` and `Fmax` are calculated for each complex (`OM@Complexes`),
  whose stocks are fished together at a common apical F, and are
  reported under the complex name, as for `FMSY`. The complex's
  yield-per-recruit is total yield per unit of unfished recruitment,
  \\\sum_k R0_k \\ YPR_k / \sum_k R0_k\\, where \\YPR_k\\ is the
  lifetime yield of a recruit to stock \\k\\, including catch taken
  after it transitions to another stock via `Herm`.

- `Fx%SPR`: apical F at which spawning-per-recruit relative to unfished
  equals each value in `SPRTarget`.

- `Fcrash`/`SPRcrash`: the apical F (and corresponding relative SPR) at
  which the per-recruit replacement line crosses the compensation ratio
  implied by steepness, evaluated against a fixed reference
  spawning-per-recruit at the first historical year – matching the
  fixed-alpha/beta stock-recruitment curve. Only defined for
  `BevertonHolt` and `Ricker` stock-recruitment models.

- `Fmed`: apical F at which the per-recruit replacement line equals the
  median historical recruits-per-spawner ratio.

- `BLow` (optional): see
  [`CalcBLow()`](https://msetool.openmse.com/reference/CalcBLow.md).

`Fx%SPR`, `Fcrash`, `SPRcrash`, and `Fmed` are calculated for each
stock. For a stock whose recruitment comes from a single other stock's
spawning production (`SRR@SPFrom`), `Fx%SPR`, `Fcrash`, `SPRcrash`, and
`Fmed` are those of the source stock, the spawning population that
drives its recruitment. Stocks that recruit from the same weighted blend
of their own spawning production (a shared spawning population, e.g. the
two sexes of a hermaphroditic species with both sexes in the spawning
output) have the spawning potential ratio of the whole population and
share its `Fx%SPR`, `Fcrash`, `SPRcrash`, and `Fmed`. For any other
stock whose `SPFrom` is a weighted blend of several stocks, `Fx%SPR`
uses the blended spawning potential ratio and `Fcrash`, `SPRcrash`, and
`Fmed` are `NA`.

The per-recruit calculations have no spatial structure: the population
is treated as a single unit, without areas or movement. In a multi-area
operating model the simulated and projected dynamics are spatial, so
fishing at one of these reference points need not give its equilibrium
spawning-per-recruit or yield-per-recruit.

## See also

[`CalcPerRecruit()`](https://msetool.openmse.com/reference/CalcPerRecruit.md),
[`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md),
[`CalcBLow()`](https://msetool.openmse.com/reference/CalcBLow.md),
[reference](https://msetool.openmse.com/reference/reference-class.md),
[`F01()`](https://msetool.openmse.com/reference/RefPoint-accessors.md),
[`FMax()`](https://msetool.openmse.com/reference/RefPoint-accessors.md),
[`FSPR()`](https://msetool.openmse.com/reference/RefPoint-accessors.md),
[`FMed()`](https://msetool.openmse.com/reference/RefPoint-accessors.md),
[`FCrash()`](https://msetool.openmse.com/reference/RefPoint-accessors.md),
[`SPRcrash()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)

openMSE Technical Manual: [Reference
Points](https://docs.openmse.com/concept-ref-points.html), [Reference
Points (technical)](https://docs.openmse.com/tech-reference-points.html)
