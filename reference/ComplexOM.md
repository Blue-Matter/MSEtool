# Stock Complex Example Operating Model

An example [om](https://msetool.openmse.com/reference/om-class.md)
object representing two stocks managed jointly as a single complex, each
exploited by one fleet. The `Complexes` slot groups both stocks so that
data and management advice are aggregated across the complex. Intended
to illustrate stock complex construction. Pairings of stocks, fleets,
and observation models are for illustration only and should not be taken
as ecologically meaningful. See also
[SingleStockOM](https://msetool.openmse.com/reference/SingleStockOM.md),
[TwoFleetOM](https://msetool.openmse.com/reference/TwoFleetOM.md), and
[MultiStockOM](https://msetool.openmse.com/reference/MultiStockOM.md)
for structural variants.

## Usage

``` r
ComplexOM
```

## Format

An [om](https://msetool.openmse.com/reference/om-class.md) object with
the following slots populated:

- **`Name`**: `"Stock Complex - Single Fleet"`.

- **`nSim`**: `8`. Number of stochastic simulations.

- **`nYear`**: `20`. Number of historical years.

- **`pYear`**: `30`. Number of projection years.

- **`Stock`**: a length-2 list of
  `[[AlbacoreExStock, ButterfishExStock]]`.

- **`Fleet`**: a length-2 list, each containing a length-1 list of
  [AsympExFleet](https://msetool.openmse.com/reference/AsympExFleet.md).
  Structure is `[[stock]][[fleet]]`. Both stocks are fished by the same
  fleet type.

- **`Obs`**: a length-1 list containing a length-1 list of
  [DataRichObs](https://msetool.openmse.com/reference/DataRichObs.md).
  Structure is `[[complex]][[fleet]]`. A single observation model
  applies to the whole complex, since data are aggregated across both
  stocks before being observed.

- **`Complexes`**: `list(StockComplex = 1:2)`. Both stocks are assigned
  to a single complex named `"StockComplex"`, so data and management
  advice are aggregated across stocks 1 and 2.

- **`Imp`**: a length-1 list containing a length-1 list of
  [FullComplianceImp](https://msetool.openmse.com/reference/FullComplianceImp.md).
  Structure is `[[complex]][[fleet]]`. Perfect TAC/ effort
  implementation and full immediate size-regulation compliance.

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

### Stock Complex

Setting `Complexes = list(StockComplex = 1:2)` instructs the operating
model to treat both stocks as a single management unit. Catch and index
data are aggregated across the complex when generating management
advice, while population dynamics are simulated independently for each
stock.

### Fleet

[AsympExFleet](https://msetool.openmse.com/reference/AsympExFleet.md) is
applied to both stocks, representing a single fleet type with asymptotic
length-based selectivity. See
[AsympExFleet](https://msetool.openmse.com/reference/AsympExFleet.md)
for full parameter details.

### Observation Model

Because both stocks are aggregated into a single complex, the `Obs` slot
is indexed by complex and fleet rather than by individual stock. A
single
[DataRichObs](https://msetool.openmse.com/reference/DataRichObs.md)
object applies to the complex as a whole: landings, discards, effort, a
commercial CPUE index, a spawning-biomass survey, and annual age- and
length-composition samples from landed and discarded fish. A
fully-monitored scenario is appropriate here since joint management of a
stock complex relies on comprehensive, aggregated data across its member
stocks. See
[DataRichObs](https://msetool.openmse.com/reference/DataRichObs.md) for
full parameter details.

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
[MultiStockOM](https://msetool.openmse.com/reference/MultiStockOM.md)
for structural variants.
[AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md),
[ButterfishExStock](https://msetool.openmse.com/reference/ButterfishExStock.md),
[AsympExFleet](https://msetool.openmse.com/reference/AsympExFleet.md),
[DataRichObs](https://msetool.openmse.com/reference/DataRichObs.md),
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
[`TwoFleetOM`](https://msetool.openmse.com/reference/TwoFleetOM.md),
[`om-class`](https://msetool.openmse.com/reference/om-class.md),
[`stocktransition-class`](https://msetool.openmse.com/reference/stocktransition-class.md)

## Examples

``` r
ComplexOM
#> 
#> ── An `?MSEtool::om-class()` Object ──
#> 
#> `Name`: "Stock Complex - Single Fleet"
#> `nSim`: 8
#> `nYear`: 20
#> `pYear`: 30
#> `Interval`: 1
#> 
#> Historical Years: "2007 - 2026 (20)"
#> Projection Years: "2027 - 2056 (30)"
#> 
#> Stocks: "Example Albacore Stock" and "Example Butterfish Stock"
#> Fleet: "AsympExFleet"
#> 
ComplexOM@Complexes
#> $StockComplex
#> [1] 1 2
#> 
nStock(ComplexOM)
#> [1] 2

MSE <- runMSE(ComplexOM, MPs = 'CurrentEffort', nSim = 2)
#> ── `Simulate()` · OM Stock Complex - Single Fleet · 2 sims · 2 stocks × 1 fleet 
#> ✔ Populated OM [675ms]
#> ✔ Initialized hist object [466ms]
#> ✔ Calculated equilibrium unfished conditions [452ms]
#> ✔ Calculated dynamic unfished conditions [20ms]
#> ✔ Optimized catchability (q) for final depletion [132ms]
#> ✔ Calculated MSY reference points [67ms]
#> ✔ Calculated historical fishery dynamics [4ms]
#> ✔ Calculated historical catch-at-size [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [328ms]
#> ✔ Generated historical data [33ms]
#> ✔ `Simulate()` completed [2.4s]
#> ── `Project()` · OM Stock Complex - Single Fleet · 2 sims · 2 stocks × 1 fleet ·
#> ✔ Prepared projections [73ms]
#> ✔ [1/1] CurrentEffort [785ms]
#> ✔ `Project()` completed [916ms]
```
