# Seasonal Spatial Example Operating Model

An example [om](https://msetool.openmse.com/reference/om-class.md)
object pairing
[SeasonalSpatialExStock](https://msetool.openmse.com/reference/SeasonalSpatialExStock.md)
with [DomeExFleet](https://msetool.openmse.com/reference/DomeExFleet.md)
and
[CommercialFleetObs](https://msetool.openmse.com/reference/CommercialFleetObs.md).
Intended to demonstrate operating models with monthly time steps,
seasonal recruitment, and age-based movement across three spatial areas.
Parameter values are illustrative only and do not represent a real stock
or fishery. See also
[SingleStockOM](https://msetool.openmse.com/reference/SingleStockOM.md),
[TwoFleetOM](https://msetool.openmse.com/reference/TwoFleetOM.md),
[MultiStockOM](https://msetool.openmse.com/reference/MultiStockOM.md),
and [ComplexOM](https://msetool.openmse.com/reference/ComplexOM.md) for
other structural configurations.

## Usage

``` r
SeasonalSpatialOM
```

## Format

An [om](https://msetool.openmse.com/reference/om-class.md) object with
the following slots populated:

- **`Name`**: `"Seasonal Spatial - Single Fleet"`.

- **`nSim`**: `8`. Number of stochastic simulations.

- **`nYear`**: `20`. Number of historical years.

- **`pYear`**: `10`. Number of projection years.

- **`Seasons`**: `12`. Monthly time steps within each calendar year.
  Must match `SeasonalSpatialExStock@Ages@Units = "month"`.

- **`Stock`**:
  [SeasonalSpatialExStock](https://msetool.openmse.com/reference/SeasonalSpatialExStock.md).
  A single [stock](https://msetool.openmse.com/reference/stock-class.md)
  object.

- **`Fleet`**:
  [DomeExFleet](https://msetool.openmse.com/reference/DomeExFleet.md). A
  single [fleet](https://msetool.openmse.com/reference/fleet-class.md)
  object.

- **`Obs`**:
  [CommercialFleetObs](https://msetool.openmse.com/reference/CommercialFleetObs.md).
  A single [obs](https://msetool.openmse.com/reference/obs-class.md)
  object.

- **`Imp`**:
  [FullComplianceImp](https://msetool.openmse.com/reference/FullComplianceImp.md).
  Perfect TAC/effort implementation and full immediate size-regulation
  compliance.

## Details

### Stock

[SeasonalSpatialExStock](https://msetool.openmse.com/reference/SeasonalSpatialExStock.md)
represents a short-lived reef fish (maximum age 36 months) with fixed
biological parameters, a seasonal recruitment pulse peaking in month 6,
and an ontogenetic habitat shift across three spatial areas (inshore
lagoon → mid-shelf reef → outer slope). See
[SeasonalSpatialExStock](https://msetool.openmse.com/reference/SeasonalSpatialExStock.md)
for full parameter details.

### Seasons

`Seasons = 12` sets the OM to monthly time steps, matching
`Ages@Units = "month"` in
[SeasonalSpatialExStock](https://msetool.openmse.com/reference/SeasonalSpatialExStock.md).
All within-year dynamics — recruitment pulses, seasonal movement, and
seasonal mortality — operate at the monthly scale during simulation.

### Fleet

[DomeExFleet](https://msetool.openmse.com/reference/DomeExFleet.md) uses
dome-shaped length-based selectivity, with reduced retention of the
largest fish. This reflects a gear type (e.g. traps or gillnets) that is
size-selective rather than retaining everything above a knife-edge
length. The effort trajectory rises gradually across the historical
period to full effort at the terminal year.

See [DomeExFleet](https://msetool.openmse.com/reference/DomeExFleet.md)
for full parameter details.

### Observation Model

[CommercialFleetObs](https://msetool.openmse.com/reference/CommercialFleetObs.md)
provides landings, discards, fishing effort, and a commercial CPUE
index. There are no fishery-independent survey or composition data,
representing a data-limited monitoring scenario typical of small-scale
reef fisheries.

See
[CommercialFleetObs](https://msetool.openmse.com/reference/CommercialFleetObs.md)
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

[SingleStockOM](https://msetool.openmse.com/reference/SingleStockOM.md),
[TwoFleetOM](https://msetool.openmse.com/reference/TwoFleetOM.md),
[MultiStockOM](https://msetool.openmse.com/reference/MultiStockOM.md),
[ComplexOM](https://msetool.openmse.com/reference/ComplexOM.md) for
structural variants.
[SeasonalSpatialExStock](https://msetool.openmse.com/reference/SeasonalSpatialExStock.md),
[DomeExFleet](https://msetool.openmse.com/reference/DomeExFleet.md),
[CommercialFleetObs](https://msetool.openmse.com/reference/CommercialFleetObs.md),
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
[`SingleStockOM`](https://msetool.openmse.com/reference/SingleStockOM.md),
[`StockTargeting()`](https://msetool.openmse.com/reference/StockTargeting.md),
[`TwoFleetOM`](https://msetool.openmse.com/reference/TwoFleetOM.md),
[`om-class`](https://msetool.openmse.com/reference/om-class.md),
[`stocktransition-class`](https://msetool.openmse.com/reference/stocktransition-class.md)

## Examples

``` r
SeasonalSpatialOM
#> 
#> ── An `?MSEtool::om-class()` Object ──
#> 
#> `Name`: "Seasonal Spatial - Single Fleet"
#> `nSim`: 8
#> `Seasons`: 12
#> `nYear`: 20
#> `pYear`: 10
#> `Interval`: 1
#> 
#> Historical Years: "2007 - 2026.9151 (240)"
#> Projection Years: "2027 - 2036.9153 (120)"
#> 
#> Stock: "Example Seasonal Spatial Stock"
#> Fleet: "DomeExFleet"
#> 

if (FALSE) { # \dontrun{
MSE <- runMSE(SeasonalSpatialOM, MPs = ExampleMPs())
} # }
```
