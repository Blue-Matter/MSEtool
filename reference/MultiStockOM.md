# Multi-Stock Multi-Fleet Example Operating Model

An example [om](https://msetool.openmse.com/reference/om-class.md)
object representing the most complex structural case: two biologically
contrasting stocks each exploited by two fleets, with observation models
varying by both stock and fleet. Intended to illustrate multi-stock,
multi-fleet OM construction in `MSEtool`. Pairings of stocks, fleets,
and observation models are for illustration only and should not be taken
as ecologically meaningful. See also
[SingleStockOM](https://msetool.openmse.com/reference/SingleStockOM.md),
[TwoFleetOM](https://msetool.openmse.com/reference/TwoFleetOM.md), and
[ComplexOM](https://msetool.openmse.com/reference/ComplexOM.md) for
simpler structural examples.

## Usage

``` r
MultiStockOM
```

## Format

An [om](https://msetool.openmse.com/reference/om-class.md) object with
the following slots populated:

- **`Name`**: `"Multi Stock - Multi Fleet"`.

- **`nSim`**: `8`. Number of stochastic simulations.

- **`nYear`**: `20`. Number of historical years.

- **`pYear`**: `30`. Number of projection years.

- **`Stock`**: a length-2 list of
  `[[AlbacoreExStock, ButterfishExStock]]`.

- **`Fleet`**: a length-2 list, each containing a length-2 list of
  `[[AsympExFleet, DomeExFleet]]`. Structure is `[[stock]][[fleet]]`.
  Both stocks are fished by the same two fleet types.

- **`Obs`**: a length-2 list with structure `[[stock]][[fleet]]`:

  - [AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md):
    `[[AgeStructuredObs, CommercialFleetObs]]`

  - [ButterfishExStock](https://msetool.openmse.com/reference/ButterfishExStock.md):
    `[[CatchAndSurveyObs, LengthStructuredObs]]`

- **`Complexes`**: `NULL`. Stocks are managed independently.

- **`Imp`**: a length-2 list with structure `[[stock]][[fleet]]`, each
  entry
  [FullComplianceImp](https://msetool.openmse.com/reference/FullComplianceImp.md).
  Perfect TAC/effort implementation and full immediate size-regulation
  compliance, for both stocks and fleets.

## Details

### Stocks

Two biologically contrasting stocks are included:

- [AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md):
  long-lived, slow-growing, low natural mortality.

- [ButterfishExStock](https://msetool.openmse.com/reference/ButterfishExStock.md):
  short-lived, fast-growing, high natural mortality.

See
[AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md)
and
[ButterfishExStock](https://msetool.openmse.com/reference/ButterfishExStock.md)
for full parameter details.

### Fleets

Both stocks are fished by the same two fleet types:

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

Observation models vary by stock and fleet, illustrating a range of
monitoring intensities across the two stocks:

- [AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md),
  Fleet 1
  ([AsympExFleet](https://msetool.openmse.com/reference/AsympExFleet.md)):
  [AgeStructuredObs](https://msetool.openmse.com/reference/AgeStructuredObs.md)
  — landings, a spawning-biomass survey, and age-composition samples
  from landed and discarded fish.

- [AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md),
  Fleet 2
  ([DomeExFleet](https://msetool.openmse.com/reference/DomeExFleet.md)):
  [CommercialFleetObs](https://msetool.openmse.com/reference/CommercialFleetObs.md)
  — landings, discards, effort, and a commercial CPUE index; no survey
  or composition data.

- [ButterfishExStock](https://msetool.openmse.com/reference/ButterfishExStock.md),
  Fleet 1
  ([AsympExFleet](https://msetool.openmse.com/reference/AsympExFleet.md)):
  [CatchAndSurveyObs](https://msetool.openmse.com/reference/CatchAndSurveyObs.md)
  — reported landings and a biomass-proportional survey index only.

- [ButterfishExStock](https://msetool.openmse.com/reference/ButterfishExStock.md),
  Fleet 2
  ([DomeExFleet](https://msetool.openmse.com/reference/DomeExFleet.md)):
  [LengthStructuredObs](https://msetool.openmse.com/reference/LengthStructuredObs.md)
  — landings, a survey, and annual length-composition samples from
  landed and discarded fish.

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
[TwoFleetOM](https://msetool.openmse.com/reference/TwoFleetOM.md),
[ComplexOM](https://msetool.openmse.com/reference/ComplexOM.md) for
simpler structural variants.
[AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md),
[ButterfishExStock](https://msetool.openmse.com/reference/ButterfishExStock.md),
[AsympExFleet](https://msetool.openmse.com/reference/AsympExFleet.md),
[DomeExFleet](https://msetool.openmse.com/reference/DomeExFleet.md),
[AgeStructuredObs](https://msetool.openmse.com/reference/AgeStructuredObs.md),
[CommercialFleetObs](https://msetool.openmse.com/reference/CommercialFleetObs.md),
[CatchAndSurveyObs](https://msetool.openmse.com/reference/CatchAndSurveyObs.md),
[LengthStructuredObs](https://msetool.openmse.com/reference/LengthStructuredObs.md),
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
[`OM()`](https://msetool.openmse.com/reference/OM.md),
[`OMControl`](https://msetool.openmse.com/reference/OMControl.md),
[`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md),
[`SeasonalSpatialOM`](https://msetool.openmse.com/reference/SeasonalSpatialOM.md),
[`SingleStockOM`](https://msetool.openmse.com/reference/SingleStockOM.md),
[`StockTargeting()`](https://msetool.openmse.com/reference/StockTargeting.md),
[`TwoFleetOM`](https://msetool.openmse.com/reference/TwoFleetOM.md),
[`om-class`](https://msetool.openmse.com/reference/om-class.md),
[`stocktransition-class`](https://msetool.openmse.com/reference/stocktransition-class.md)

## Examples

``` r
MultiStockOM
#> 
#> ── An `?MSEtool::om-class()` Object ──
#> 
#> `Name`: "Multi Stock - Multi Fleet"
#> `nSim`: 8
#> `nYear`: 20
#> `pYear`: 30
#> `Interval`: 1
#> 
#> Historical Years: "2007 - 2026 (20)"
#> Projection Years: "2027 - 2056 (30)"
#> 
#> Stocks: "Example Albacore Stock" and "Example Butterfish Stock"
#> Fleets: "AsympExFleet" and "DomeExFleet"
#> 
nStock(MultiStockOM)
#> [1] 2
nFleet(MultiStockOM)
#> [1] 2

if (FALSE) { # \dontrun{
MSE <- runMSE(MultiStockOM, MPs = ExampleMPs())
} # }
```
