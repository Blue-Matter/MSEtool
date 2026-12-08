# Calculate MSY Reference Points

Computes maximum sustainable yield (MSY) biological reference points for
all complexes in a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[om](https://msetool.openmse.com/reference/om-class.md) object by
identifying the apical fishing mortality that maximises total yield,
accounting for the stock-recruitment relationship. Results are stored in
`Hist@Reference@MSY` and the updated
[hist](https://msetool.openmse.com/reference/hist-class.md) object is
returned.

## Usage

``` r
CalcMSY(
  Hist,
  Years = NULL,
  type = c("Removals", "Landings"),
  parallel = FALSE,
  silent = FALSE
)
```

## Arguments

- Hist:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [om](https://msetool.openmse.com/reference/om-class.md) object. If an
  `om` is supplied it is first converted to a `hist` object.

- Years:

  Integer vector of years for which reference points are evaluated.
  Biological and fishery parameters are subset to these years. If `NULL`
  (default), the final historical year is used.

- type:

  Character. Whether MSY is defined in terms of total removals (landings
  plus dead discards) or landings only. One of `'Removals'` (default) or
  `'Landings'`.

- parallel:

  Logical. If `TRUE`, calculates reference points across simulations in
  parallel using a `future` plan established by
  [`SetupParallel()`](https://msetool.openmse.com/reference/SetupParallel.md).
  Falls back to sequential execution with a warning if no parallel plan
  is active. Default `FALSE`.

- silent:

  Logical. If `TRUE`, suppresses progress messages. Default `FALSE`.

## Value

An a
[refpointsMSY](https://msetool.openmse.com/reference/refpointsMSY-class.md)
object.

## Details

### Complexes

Reference points are calculated separately for each complex defined in
`Hist@OM@Complexes`. Within each complex:

- `FMSY` is the single apical fishing mortality maximising total yield
  across all stocks in the complex.

- Fleet-specific F is distributed according to effort-weighted
  catchability and selectivity.

- Stock-level quantities (`BMSY`, `SBMSY`, etc.) are reported for each
  stock evaluated at the complex-level `FMSY`.

### Seasonal models

For seasonal models (`Seasons > 1`) the reference points are annual
quantities: `FMSY` is the annual apical fishing mortality (seasonal
fishing mortality at age summed over the seasons of the year, maximum
over ages), `MSYLandings`/`MSYDiscards` are annual totals, and
`BMSY`/`SBMSY`/`SPMSY` are the biomass or spawning production in the
reference season(s) (see
[`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md)).

### Spatial structure

The reference points are calculated from equilibrium per-recruit
dynamics with no spatial structure: the population is treated as a
single unit, without areas or movement, and the fishing mortality at age
of every fleet applies to the whole population. In a multi-area
operating model the simulated and projected dynamics are spatial, and
the fishing mortality a fleet exerts depends on how the population and
fishing effort are distributed among areas (spatial targeting, closures,
and movement). Fishing at `FMSY` in a multi-area operating model (e.g.
with `refFMSY`) therefore need not give `SB/SBMSY = 1` or a yield of
`MSY`.

## See also

[`CalcPerRecruit()`](https://msetool.openmse.com/reference/CalcPerRecruit.md),
[`CalcSPR0()`](https://msetool.openmse.com/reference/CalcSPR0.md),
[refpointsMSY](https://msetool.openmse.com/reference/refpointsMSY-class.md),
[`SetupParallel()`](https://msetool.openmse.com/reference/SetupParallel.md)

openMSE Technical Manual: [Reference
Points](https://docs.openmse.com/concept-ref-points.html), [MSY
Reference
Points](https://docs.openmse.com/tech-reference-points.html#sec-tech-refpoints-msy)
