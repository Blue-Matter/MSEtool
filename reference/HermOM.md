# Hermaphroditic Grouper Example Operating Model

An example [om](https://msetool.openmse.com/reference/om-class.md)
object representing a monandric protogynous grouper (*Epinephelus*
spp.): a female stock and a male stock, each exploited by two fleets.
Every fish is born female; males arise only when females change sex.

## Usage

``` r
HermOM
```

## Format

An [om](https://msetool.openmse.com/reference/om-class.md) object with
the following slots populated:

- **`Name`**: `"Hermaphroditic Grouper"`.

- **`nSim`**: `8`. Number of stochastic simulations.

- **`nYear`**: `20`. Number of historical years.

- **`pYear`**: `30`. Number of projection years.

- **`Stock`**: a length-2 list of
  `[[GrouperFemaleExStock, GrouperMaleExStock]]`.

- **`Fleet`**: a length-2 list, each containing a length-2 list of
  `[[AsympExFleet, DomeExFleet]]`. Structure is `[[stock]][[fleet]]`.
  Both stocks are fished by the same two fleet types.

- **`Obs`**: a length-1 list (one complex) containing a length-2 list of
  `[[AgeStructuredObs, CommercialFleetObs]]`.

- **`Imp`**: a length-1
  [FullComplianceImp](https://msetool.openmse.com/reference/FullComplianceImp.md),
  broadcast to both stocks and fleets. Perfect TAC/effort implementation
  and full immediate size-regulation compliance.

- **`Herm`**: a length-1 list containing one
  [stocktransition](https://msetool.openmse.com/reference/stocktransition-class.md)
  object (built via
  [`Herm()`](https://msetool.openmse.com/reference/Herm.md))
  transitioning individuals from the female stock into the male stock as
  they age. See `## Herm Transition` below.

- **`Complexes`**: `list(Grouper = 1:2)`. Both stocks form one complex,
  so data are aggregated and reference points are calculated across both
  sexes.

## Details

The two stocks are linked by two mechanisms:
[`Herm()`](https://msetool.openmse.com/reference/Herm.md) moves a
fraction of females into the male stock as they age, and `SRR@SPFrom`
makes the female stock's spawning production the source of all
recruitment.

Intended to illustrate both mechanisms together on a realistic case
study. Pairings of stocks, fleets, and observation models are for
illustration only and should not be taken as ecologically meaningful.
See also
[MultiStockOM](https://msetool.openmse.com/reference/MultiStockOM.md)
for a non-hermaphroditic two-stock example.

### Stocks

[GrouperFemaleExStock](https://msetool.openmse.com/reference/GrouperExStock.md)
and
[GrouperMaleExStock](https://msetool.openmse.com/reference/GrouperExStock.md)
share an identical age structure (`Ages@Classes = 0:30`) - required for
the [`Herm()`](https://msetool.openmse.com/reference/Herm.md)
transition, which reclassifies individuals age-for-age between the two
stocks. Males grow to a larger size than females. See
[GrouperFemaleExStock](https://msetool.openmse.com/reference/GrouperExStock.md)/[GrouperMaleExStock](https://msetool.openmse.com/reference/GrouperExStock.md)
for full parameter details.

### Fleets

Both stocks are fished by the same two fleet types, as in
[MultiStockOM](https://msetool.openmse.com/reference/MultiStockOM.md):

- [AsympExFleet](https://msetool.openmse.com/reference/AsympExFleet.md):
  asymptotic length-based selectivity; effort stabilises early in the
  historical period.

- [DomeExFleet](https://msetool.openmse.com/reference/DomeExFleet.md):
  dome-shaped selectivity; effort increases gradually across the
  historical period.

### Observation Model

The complex uses the same pair of observation models by fleet:
[AgeStructuredObs](https://msetool.openmse.com/reference/AgeStructuredObs.md)
(landings, a spawning-biomass survey, and age-composition samples) on
the
[AsympExFleet](https://msetool.openmse.com/reference/AsympExFleet.md)
fleet, and
[CommercialFleetObs](https://msetool.openmse.com/reference/CommercialFleetObs.md)
(landings, discards, effort, and a commercial CPUE index) on the
[DomeExFleet](https://msetool.openmse.com/reference/DomeExFleet.md)
fleet.

### Implementation Error

[FullComplianceImp](https://msetool.openmse.com/reference/FullComplianceImp.md)
models perfect implementation - realised TAC/effort always equal advice
exactly, and size-regulation advice is adopted immediately. See
[`Imp()`](https://msetool.openmse.com/reference/Imp.md) for details.

### Recruitment and Spawning

Only the female stock spawns and receives recruits. The male stock has
`R0 = 0` and `SPFrom = "Example Grouper Female Stock"`: it has no
recruitment of its own, and its catchability in the historical depletion
fit follows the female stock's. Spawning production is that of the
female stock only, so recruitment does not depend on the number of
males.

### Herm Transition

[`Herm()`](https://msetool.openmse.com/reference/Herm.md) physically
moves individuals from one stock's numbers-at-age into another's as they
age. `HermOM@Herm` is a
[stocktransition](https://msetool.openmse.com/reference/stocktransition-class.md)
object,
`Herm(From = "Example Grouper Female Stock", To = "Example Grouper Male Stock", Frac = ...)`,
where `Frac` is the cumulative fraction of individuals remaining female
by age: close to 1 at young ages, decreasing smoothly (a logistic curve
centred on age 10) toward 0 by the oldest ages. Sex change depends on
age only. Once transitioned, an individual is an age-matched male from
that point on: weight, maturity, natural mortality, and selectivity are
all determined by the male stock's own biology.

Equilibrium and reference point calculations follow each cohort of
female recruits through sex change, so male equilibrium numbers and male
catch are included in MSY and yield-per-recruit reference points.

## See also

[MultiStockOM](https://msetool.openmse.com/reference/MultiStockOM.md)
for a non-hermaphroditic two-stock structural variant.
[GrouperFemaleExStock](https://msetool.openmse.com/reference/GrouperExStock.md),
[GrouperMaleExStock](https://msetool.openmse.com/reference/GrouperExStock.md),
[AsympExFleet](https://msetool.openmse.com/reference/AsympExFleet.md),
[DomeExFleet](https://msetool.openmse.com/reference/DomeExFleet.md),
[AgeStructuredObs](https://msetool.openmse.com/reference/AgeStructuredObs.md),
[CommercialFleetObs](https://msetool.openmse.com/reference/CommercialFleetObs.md),
[FullComplianceImp](https://msetool.openmse.com/reference/FullComplianceImp.md)
for the component objects.
[`SRR()`](https://msetool.openmse.com/reference/SRR.md) for `SPFrom`,
[`Herm()`](https://msetool.openmse.com/reference/Herm.md) and
[stocktransition](https://msetool.openmse.com/reference/stocktransition-class.md)
for the transition mechanism.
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
HermOM
#> 
#> ── An `?MSEtool::om-class()` Object ──
#> 
#> `Name`: "Hermaphroditic Grouper"
#> `nSim`: 8
#> `nYear`: 20
#> `pYear`: 30
#> `Interval`: 1
#> 
#> Historical Years: "2007 - 2026 (20)"
#> Projection Years: "2027 - 2056 (30)"
#> 
#> Stocks: "Example Grouper Female Stock" and "Example Grouper Male Stock"
#> Fleets: "AsympExFleet" and "DomeExFleet"
#> 
nStock(HermOM)
#> [1] 2
HermOM@Herm
#> [[1]]
#> 
#> ── A `?MSEtool::stocktransition-class()` Object ──
#> 
#> `From`: "Example Grouper Female Stock"
#> `To`: "Example Grouper Male Stock"
#> 
#> `Frac`: "1 x 31" array ("Sim, Age")
#> Age range: 0 and 30
#> 

if (FALSE) { # \dontrun{
MSE <- runMSE(HermOM, MPs = ExampleMPs())
} # }
```
