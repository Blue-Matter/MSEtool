# Simulate Operating Model Dynamics

Simulate historical fishery dynamics and calculate reference points for
an [om](https://msetool.openmse.com/reference/om-class.md) or
[OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md)
object. Returns a populated
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[Hist-class](https://msetool.openmse.com/reference/hist-class.md) object
containing historical population dynamics, fishery data, and reference
points.

## Usage

``` r
Simulate(
  OM = NULL,
  parallel = FALSE,
  silent = FALSE,
  nSim = NULL,
  nsim = NULL,
  control = SimControl(),
  Reduce = TRUE,
  refpointsMSY = NULL,
  ...
)
```

## Arguments

- OM:

  An [om](https://msetool.openmse.com/reference/om-class.md) or
  [OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md)
  object. If `NULL` (default),
  [`MSEtool::SingleStockOM`](https://msetool.openmse.com/reference/SingleStockOM.md)
  is used.

- parallel:

  Logical. Use parallel processing (across simulations) for MSY
  reference point calculation (see
  [`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md)),
  final-depletion catchability calibration, reference yield calculation,
  and historical data generation? Requires a `future` plan established
  by
  [`SetupParallel()`](https://msetool.openmse.com/reference/SetupParallel.md)
  – errors if `TRUE` and no plan is active. Only used for
  [om](https://msetool.openmse.com/reference/om-class.md) objects.
  Default `FALSE`.

- silent:

  Logical. Suppress progress messages if `TRUE`. Default `FALSE`.

- nSim:

  Integer. Number of simulation replicates. If `NULL` (default), the
  value in `OM` is used. Only used for
  [om](https://msetool.openmse.com/reference/om-class.md) objects; use
  `nsim` for
  [OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md)
  objects.

- nsim:

  Integer. Synonym for `nSim` for
  [OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md)
  objects. If `NULL` (default), `nSim` is used if provided.

- control:

  A
  [`SimControl()`](https://msetool.openmse.com/reference/SimControl.md)
  object controlling which optional calculations are performed. Only
  used for [om](https://msetool.openmse.com/reference/om-class.md)
  objects. Default
  [`SimControl()`](https://msetool.openmse.com/reference/SimControl.md).

- Reduce:

  Logical. Reduce object size after simulation for memory efficiency?
  Default `TRUE`. See
  [`ReduceDims()`](https://msetool.openmse.com/reference/ReduceDims.md).

- refpointsMSY:

  A pre-calculated
  [refpointsMSY](https://msetool.openmse.com/reference/refpointsMSY-class.md)
  object (e.g. from a previous `Simulate()` or
  [`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md) call),
  or `NULL` (default). If supplied, it is used directly as
  `Hist@Reference@MSY` and the (expensive) MSY reference point
  calculation is skipped – `control`'s `MSYRefs` setting is ignored in
  this case. Only valid if it was calculated for an `OM` with the same
  `nSim`, stock/complex names, and reference year as the `OM` supplied
  here; an incompatible object throws an error rather than being
  silently ignored. Only used for
  [om](https://msetool.openmse.com/reference/om-class.md) objects.

- ...:

  Not used.

## Value

- If `OM` is an [om](https://msetool.openmse.com/reference/om-class.md)
  object: a [hist](https://msetool.openmse.com/reference/hist-class.md)
  object.

- If `OM` is an
  [OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md)
  object: a
  [Hist-legacy](https://msetool.openmse.com/reference/Hist-legacy-class.md)
  object.

## Details

`Simulate()` accepts both
[om](https://msetool.openmse.com/reference/om-class.md) and legacy
[OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md)
objects, dispatching on the class of `OM`.

### `OM@Control`

`OM@Control` holds optional settings that modify the simulated dynamics,
such as the basis for MSY reference points (`MSYType`), the years they
are calculated at (`RefYears`), and which operating model quantities are
passed to MPs (`DataOM`). See
[OMControl](https://msetool.openmse.com/reference/OMControl.md).

### Reference points

MSY reference points
([`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md)) and
the per-recruit reference points F0.1, Fmax, Fx%SPR, Fmed, Fcrash, and
SPRcrash
([`CalcRefPoints()`](https://msetool.openmse.com/reference/CalcRefPoints.md))
are calculated from equilibrium per-recruit dynamics with no spatial
structure: the population is treated as a single unit, without areas or
movement. In a multi-area operating model the historical and projected
dynamics are spatial, and the realised fishing mortality depends on the
distribution of the population and fishing effort among areas (spatial
targeting, closures, and movement), so fishing at `FMSY` (e.g. with
`refFMSY`) need not give `SB/SBMSY = 1`. Which reference points are
calculated is set by `control` (see
[`SimControl()`](https://msetool.openmse.com/reference/SimControl.md)).

## See also

[`OM()`](https://msetool.openmse.com/reference/OM.md),
[`runMSE()`](https://msetool.openmse.com/reference/runMSE.md)

openMSE Technical Manual: [Running the
Simulation](https://docs.openmse.com/concept-simulate-project.html),
[Historical Population
Dynamics](https://docs.openmse.com/tech-historical.html)

## Examples

``` r
# \donttest{
# Simulate using the default example OM
hist <- Simulate(nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [715ms]
#> ✔ Initialized hist object [522ms]
#> ✔ Calculated equilibrium unfished conditions [570ms]
#> ✔ Calculated dynamic unfished conditions [30ms]
#> ✔ Optimized catchability (q) for final depletion [60ms]
#> ✔ Calculated MSY reference points [109ms]
#> ✔ Calculated historical fishery dynamics [8ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [595ms]
#> ✔ Generated historical data [47ms]
#> ✔ `Simulate()` completed [2.9s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.

# Simulate with specific options
hist <- Simulate(
  OM      = SingleStockOM,
  nSim    = 2,
  control = SimControl(RefLandings = TRUE, GenerateData = FALSE),
  silent  = TRUE
)
# }
```
