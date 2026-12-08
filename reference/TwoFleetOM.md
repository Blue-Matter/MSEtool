# Two-Fleet Example Operating Model

An example [om](https://msetool.openmse.com/reference/om-class.md)
object representing a single stock exploited by two fleets with
contrasting selectivity patterns and monitoring intensities. Intended to
illustrate multi-fleet OM construction in `MSEtool`. Pairings of stocks,
fleets, and observation models are for illustration only and should not
be taken as ecologically meaningful. See also
[SingleStockOM](https://msetool.openmse.com/reference/SingleStockOM.md),
[ComplexOM](https://msetool.openmse.com/reference/ComplexOM.md), and
[MultiStockOM](https://msetool.openmse.com/reference/MultiStockOM.md)
for structural variants.

## Usage

``` r
TwoFleetOM
```

## Format

An [om](https://msetool.openmse.com/reference/om-class.md) object with
the following slots populated:

- **`Name`**: `"Single Stock - Two Fleets"`.

- **`nSim`**: `8`. Number of stochastic simulations.

- **`nYear`**: `20`. Number of historical years.

- **`pYear`**: `30`. Number of projection years.

- **`Stock`**:
  [AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md).
  A single [stock](https://msetool.openmse.com/reference/stock-class.md)
  object.

- **`Fleet`**: a length-1 list containing a length-2 list of
  `[[AsympExFleet, DomeExFleet]]`. Structure is `[[stock]][[fleet]]`.

- **`Obs`**: a length-1 list containing a length-2 list of
  `[[AgeStructuredObs, CatchAndSurveyObs]]`. Structure is
  `[[stock]][[fleet]]`. Fleet 1 has a data-moderate age-structured
  monitoring programme; Fleet 2 has catch and a survey only.

- **`Imp`**: a length-1 list containing a length-2 list of
  [FullComplianceImp](https://msetool.openmse.com/reference/FullComplianceImp.md).
  Structure is `[[stock]][[fleet]]`. Perfect TAC/ effort implementation
  and full immediate size-regulation compliance.

## Details

### Stock

[AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md)
represents a long-lived, slow-growing large pelagic species with low
natural mortality. See
[AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md)
for full parameter details.

### Fleets

Two contrasting fleets are included:

- [AsympExFleet](https://msetool.openmse.com/reference/AsympExFleet.md):
  asymptotic length-based selectivity; effort stabilises early in the
  historical period.

- [DomeExFleet](https://msetool.openmse.com/reference/DomeExFleet.md):
  dome-shaped selectivity; effort increases gradually across the
  historical period.

See
[AsympExFleet](https://msetool.openmse.com/reference/AsympExFleet.md)
and [DomeExFleet](https://msetool.openmse.com/reference/DomeExFleet.md)
for full parameter details.

### Observation Models

Each fleet has its own observation model, illustrating a contrast
between a well-monitored commercial fleet and a less-monitored one:

- Fleet 1
  ([AsympExFleet](https://msetool.openmse.com/reference/AsympExFleet.md))
  uses
  [AgeStructuredObs](https://msetool.openmse.com/reference/AgeStructuredObs.md):
  landings, a spawning-biomass survey, and annual age-composition
  samples from landed and discarded fish.

- Fleet 2
  ([DomeExFleet](https://msetool.openmse.com/reference/DomeExFleet.md))
  uses
  [CatchAndSurveyObs](https://msetool.openmse.com/reference/CatchAndSurveyObs.md):
  reported landings and a biomass-proportional survey index only, with
  no composition data.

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

[SingleStockOM](https://msetool.openmse.com/reference/SingleStockOM.md),
[ComplexOM](https://msetool.openmse.com/reference/ComplexOM.md),
[MultiStockOM](https://msetool.openmse.com/reference/MultiStockOM.md)
for structural variants.
[AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md),
[AsympExFleet](https://msetool.openmse.com/reference/AsympExFleet.md),
[DomeExFleet](https://msetool.openmse.com/reference/DomeExFleet.md),
[AgeStructuredObs](https://msetool.openmse.com/reference/AgeStructuredObs.md),
[CatchAndSurveyObs](https://msetool.openmse.com/reference/CatchAndSurveyObs.md),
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
[`SingleStockOM`](https://msetool.openmse.com/reference/SingleStockOM.md),
[`StockTargeting()`](https://msetool.openmse.com/reference/StockTargeting.md),
[`om-class`](https://msetool.openmse.com/reference/om-class.md),
[`stocktransition-class`](https://msetool.openmse.com/reference/stocktransition-class.md)

## Examples

``` r
TwoFleetOM
#> 
#> ── An `?MSEtool::om-class()` Object ──
#> 
#> `Name`: "Single Stock - Two Fleets"
#> `nSim`: 8
#> `nYear`: 20
#> `pYear`: 30
#> `Interval`: 1
#> 
#> Historical Years: "2007 - 2026 (20)"
#> Projection Years: "2027 - 2056 (30)"
#> 
#> Stock: "Example Albacore Stock"
#> Fleets: "AsympExFleet" and "DomeExFleet"
#> 
nFleet(TwoFleetOM)
#> [1] 2

MSE <- runMSE(TwoFleetOM, MPs = 'CurrentEffort', nSim = 2)
#> ── `Simulate()` · OM Single Stock - Two Fleets · 2 sims · 1 stock × 2 fleets ───
#> ✔ Populated OM [488ms]
#> ✔ Initialized hist object [373ms]
#> ✔ Calculated equilibrium unfished conditions [355ms]
#> ✔ Calculated dynamic unfished conditions [17ms]
#> ✔ Optimized catchability (q) for final depletion [144ms]
#> ✔ Calculated MSY reference points [73ms]
#> ✔ Calculated historical fishery dynamics [6ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [252ms]
#> ✔ Generated historical data [71ms]
#> ✔ `Simulate()` completed [1.9s]
#> ℹ 4 assumptions recorded. Use `Log(hist)` to view.
#> ── `Project()` · OM Single Stock - Two Fleets · 2 sims · 1 stock × 2 fleets · 1 
#> ✔ Prepared projections [63ms]
#> ✔ [1/1] CurrentEffort [652ms]
#> ✔ `Project()` completed [785ms]
#> ℹ 4 assumptions recorded. Use `Log(mse)` to view.
```
