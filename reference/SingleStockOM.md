# Single Stock Example Operating Model

An example [om](https://msetool.openmse.com/reference/om-class.md)
object representing the simplest operating model structure: one stock
and one fleet. Intended to illustrate basic OM construction and use in
`MSEtool`. Pairings of stocks, fleets, and observation models are for
illustration only and should not be taken as ecologically meaningful.
See also
[TwoFleetOM](https://msetool.openmse.com/reference/TwoFleetOM.md),
[ComplexOM](https://msetool.openmse.com/reference/ComplexOM.md), and
[MultiStockOM](https://msetool.openmse.com/reference/MultiStockOM.md)
for more complex structural examples.

## Usage

``` r
SingleStockOM
```

## Format

An [om](https://msetool.openmse.com/reference/om-class.md) object with
the following slots populated:

- **`Name`**: `"Single Stock - Single Fleet"`.

- **`nSim`**: `8`. Number of stochastic simulations.

- **`nYear`**: `20`. Number of historical years.

- **`pYear`**: `30`. Number of projection years.

- **`Stock`**:
  [AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md).
  A single [stock](https://msetool.openmse.com/reference/stock-class.md)
  object.

- **`Fleet`**: a length-1 list containing a length-1 list of
  [AsympExFleet](https://msetool.openmse.com/reference/AsympExFleet.md).
  Structure is `[[stock]][[fleet]]`.

- **`Obs`**: a length-1 list containing a length-1 list of
  [AgeStructuredObs](https://msetool.openmse.com/reference/AgeStructuredObs.md).
  Structure is `[[stock]][[fleet]]`.

- **`Imp`**: a length-1 list containing a length-1 list of
  [FullComplianceImp](https://msetool.openmse.com/reference/FullComplianceImp.md).
  Structure is `[[stock]][[fleet]]`. Perfect TAC/ effort implementation
  and full immediate size-regulation compliance.

## Details

### Stock

[AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md)
represents a long-lived, slow-growing pelagic species with low natural
mortality. See
[AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md)
for full parameter details.

### Fleet

[AsympExFleet](https://msetool.openmse.com/reference/AsympExFleet.md)
represents a fleet with asymptotic length-based selectivity and effort
that stabilises early in the historical period. See
[AsympExFleet](https://msetool.openmse.com/reference/AsympExFleet.md)
for full parameter details.

### Observation Model

[AgeStructuredObs](https://msetool.openmse.com/reference/AgeStructuredObs.md)
provides landings, a spawning-biomass survey, and annual age-composition
samples from both landed and discarded fish — a data-moderate scenario
typical of stocks assessed with a statistical catch-at-age model. See
[AgeStructuredObs](https://msetool.openmse.com/reference/AgeStructuredObs.md)
for full parameter details.

### Implementation Error

[FullComplianceImp](https://msetool.openmse.com/reference/FullComplianceImp.md)
models perfect implementation: `TAC@Mean = 1`/ `SD = 0` and
`Effort@Mean = 1`/`SD = 0` mean realised TAC/effort always equal advice
exactly, and any size-regulation advice (a change to
`Advice@Retention`/`Advice@Selectivity`) is adopted immediately by the
whole fleet. See [`Imp()`](https://msetool.openmse.com/reference/Imp.md)
for details, and
[OverageImp](https://msetool.openmse.com/reference/OverageImp.md),
[UnderageImp](https://msetool.openmse.com/reference/UnderageImp.md),
[PartialSizeComplianceImp](https://msetool.openmse.com/reference/PartialSizeComplianceImp.md)
for contrasting examples.

## See also

[TwoFleetOM](https://msetool.openmse.com/reference/TwoFleetOM.md),
[ComplexOM](https://msetool.openmse.com/reference/ComplexOM.md),
[MultiStockOM](https://msetool.openmse.com/reference/MultiStockOM.md)
for structural variants.
[AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md),
[AsympExFleet](https://msetool.openmse.com/reference/AsympExFleet.md),
[AgeStructuredObs](https://msetool.openmse.com/reference/AgeStructuredObs.md),
[FullComplianceImp](https://msetool.openmse.com/reference/FullComplianceImp.md)
for the component objects.
[`OM()`](https://msetool.openmse.com/reference/OM.md),
[om](https://msetool.openmse.com/reference/om-class.md),
[`runMSE()`](https://msetool.openmse.com/reference/runMSE.md),
[`PopulateOM()`](https://msetool.openmse.com/reference/PopulateOM.md),
[`ExampleMPs()`](https://msetool.openmse.com/reference/ExampleMPs.md)

openMSE Technical Manual: [Example OM
Objects](https://docs.openmse.com/om-built-in.html#sec-exampleOM)

Other om:
[`CatchFrac()`](https://msetool.openmse.com/reference/FleetAllocation.md),
[`ComplexOM`](https://msetool.openmse.com/reference/ComplexOM.md),
[`Complexes()`](https://msetool.openmse.com/reference/Complexes.md),
[`DataLag()`](https://msetool.openmse.com/reference/DataLag.md),
[`EffortAllocation()`](https://msetool.openmse.com/reference/EffortAllocation.md),
[`Herm()`](https://msetool.openmse.com/reference/Herm.md),
[`HermOM`](https://msetool.openmse.com/reference/HermOM.md),
[`HistoricalWeight()`](https://msetool.openmse.com/reference/SeasonalAllocation.md),
[`InterimAdvice()`](https://msetool.openmse.com/reference/InterimAdvice.md),
[`Interval()`](https://msetool.openmse.com/reference/Interval.md),
[`MPStartYear()`](https://msetool.openmse.com/reference/MPStartYear.md),
[`MultiStockOM`](https://msetool.openmse.com/reference/MultiStockOM.md),
[`OM()`](https://msetool.openmse.com/reference/OM.md),
[`OMControl`](https://msetool.openmse.com/reference/OMControl.md),
[`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md),
[`SeasonalSpatialOM`](https://msetool.openmse.com/reference/SeasonalSpatialOM.md),
[`StockTargeting()`](https://msetool.openmse.com/reference/StockTargeting.md),
[`TwoFleetOM`](https://msetool.openmse.com/reference/TwoFleetOM.md),
[`om-class`](https://msetool.openmse.com/reference/om-class.md),
[`stocktransition-class`](https://msetool.openmse.com/reference/stocktransition-class.md)

## Examples

``` r
SingleStockOM
#> 
#> ── An `?MSEtool::om-class()` Object ──
#> 
#> `Name`: "Single Stock - Single Fleet"
#> `nSim`: 8
#> `nYear`: 20
#> `pYear`: 30
#> `Interval`: 1
#> 
#> Historical Years: "2007 - 2026 (20)"
#> Projection Years: "2027 - 2056 (30)"
#> 
#> Stock: "Example Albacore Stock"
#> Fleet: "AsympExFleet"
#> 
Stock(SingleStockOM)
#> $`Example Albacore Stock`
#> 
#> ── A `?MSEtool::stock-class()` Object ──
#> 
#> `Name`: "Example Albacore Stock"
#> `CommonName`: "Albacore"
#> `Species`: "Thunnus alalunga"
#> 
#> `Ages`: an `?MSEtool::Ages()` Object
#> `Length`: a `?MSEtool::Length()` Object
#> `Weight`: a `?MSEtool::Weight()` Object
#> `NaturalMortality`: a `?MSEtool::NaturalMortality()` Object
#> `Maturity`: a `?MSEtool::Maturity()` Object
#> `Fecundity`: not specified
#> `SRR`: a `?MSEtool::SRR()` Object
#> `Spatial`: a `?MSEtool::Spatial()` Object
#> `Depletion`: a `?MSEtool::Depletion()` Object
#> `ProcessError`: not specified
#> 
Fleet(SingleStockOM)
#> $`Example Albacore Stock`
#> $`Example Albacore Stock`$AsympExFleet
#> 
#> ── A `?MSEtool::fleet-class()` Object ──
#> 
#> `Name`: "AsympExFleet"
#> 
#> `Effort`: an `?MSEtool::Effort()` Object
#> `Catchability`: not specified
#> `Selectivity`: a `?MSEtool::Selectivity()` Object
#> `Retention`: a `?MSEtool::Retention()` Object
#> `DiscardMortality`: not specified
#> `Closure`: not specified
#> `WeightFleetRetained`: not specified
#> `WeightFleetSelected`: not specified
#> 
#> 

MSE <- runMSE(SingleStockOM, MPs = 'CurrentEffort', nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [364ms]
#> ✔ Initialized hist object [330ms]
#> ✔ Calculated equilibrium unfished conditions [264ms]
#> ✔ Calculated dynamic unfished conditions [15ms]
#> ✔ Optimized catchability (q) for final depletion [29ms]
#> ✔ Calculated MSY reference points [78ms]
#> ✔ Calculated historical fishery dynamics [4ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [257ms]
#> ✔ Generated historical data [22ms]
#> ✔ `Simulate()` completed [1.5s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 1 MP ────────────────
#> ✔ Prepared projections [50ms]
#> ✔ [1/1] CurrentEffort [615ms]
#> ✔ `Project()` completed [712ms]
#> ℹ 1 assumption recorded. Use `Log(mse)` to view.
```
