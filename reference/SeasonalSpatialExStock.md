# Seasonal Spatial Example Stock

An example [stock](https://msetool.openmse.com/reference/stock-class.md)
object representing a short-lived tropical reef fish with monthly time
steps, seasonal recruitment, and an ontogenetic habitat shift across
three spatial areas. All biological parameters are fixed (no stochastic
bounds). This object is intended to demonstrate seasonal and spatial
model features rather than reflect a real species.

## Usage

``` r
SeasonalSpatialExStock
```

## Format

A [stock](https://msetool.openmse.com/reference/stock-class.md) object
with the following slots populated:

- `Name`: `"Example Seasonal Spatial Stock"`.

- `CommonName`: `"Reef Fish"`.

- `Species`: `"Example species"`.

- `Ages`: An [`Ages()`](https://msetool.openmse.com/reference/Ages.md)
  object with `MaxAge = 36` months (`Units = "month"`), giving 37
  monthly age classes expressed in years (0, 1/12, 2/12, …, 3).

- `Length`: A
  [`Length()`](https://msetool.openmse.com/reference/Length.md) object
  with fixed von Bertalanffy parameters — `Linf = 30` cm, `K = 0.8`
  yr^-1^, `t0 = -0.1` yr — and `CVatAge = 0.1`.

- `Weight`: A
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md) object
  with allometric parameters `alpha = 1e-05` and `beta = 3`.

- `NaturalMortality`: A
  [`NaturalMortality()`](https://msetool.openmse.com/reference/NaturalMortality.md)
  object with fixed `M = 0.09` per month (~1.1 yr^-1^). This is a
  per-time-step rate and must match `Ages@Units = "month"` (see
  Details).

- `Maturity`: A
  [`Maturity()`](https://msetool.openmse.com/reference/Maturity.md)
  object with fixed logistic maturity-at-length parameters `L50 = 15` cm
  and `L50_95 = 3` cm.

- `Fecundity`: An empty
  [`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md)
  object; fecundity-at-age is computed internally during population (see
  Details).

- `SRR`: A [`SRR()`](https://msetool.openmse.com/reference/SRR.md)
  object with Beverton-Holt steepness `h = 0.7`, seasonal unfished
  recruitment from
  [`SetSeasonalR0()`](https://msetool.openmse.com/reference/SetSeasonalR0.md)
  with an annual pulse peaking in month 6 (`Sigma = 1.5` months),
  recruitment variability `SD = 0.4`, and autocorrelation `AC = 0.3`.

- `Spatial`: A
  [`Spatial()`](https://msetool.openmse.com/reference/Spatial.md) object
  specifying a three-area ontogenetic habitat shift (see Details).

- `Depletion`: A
  [`Depletion()`](https://msetool.openmse.com/reference/Depletion.md)
  object with terminal depletion of 35% of `B0`.

- `nYear`, `pYear`, `nSim`, `CurrentYear`, `Years`, `Seasons`: Set by
  [`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md).

- `Misc`: Empty list for user-defined information.

- `Log`: Internal list for tracking object state.

## Details

### Monthly Time Steps

`Ages@Units = "month"` sets the within-year resolution to monthly time
steps. This stock should be paired with an
[`OM()`](https://msetool.openmse.com/reference/OM.md) with
`Seasons = 12`.
[`CalcAgeClasses()`](https://msetool.openmse.com/reference/CalcAgeClasses.md)
produces 37 age classes from 0 to 3 years in steps of 1/12 year.

### Seasonal Recruitment

[`SetSeasonalR0()`](https://msetool.openmse.com/reference/SetSeasonalR0.md)
distributes annual unfished recruitment (`AnnualR0 = 1000`) across
months using a Gaussian curve centred on month 6 with standard deviation
1.5 months, creating a sharply seasonal pulse.

### Spatial Structure

The three areas represent a linear inshore-to-offshore gradient:

|      |                           |               |
|------|---------------------------|---------------|
| Area | Habitat                   | Relative size |
| 1    | Inshore lagoon / seagrass | 15%           |
| 2    | Mid-shelf reef flat       | 35%           |
| 3    | Outer reef slope          | 50%           |

The unfished biomass distribution shifts progressively from Area 1
(juveniles) to Area 3 (adults) with age, specified via a
`Sim × Area × Age` array of Gaussian curves centred at months 1, 18, and
36 respectively. Movement is constrained by adjacency: `FracOther`
connects Areas 1-2 and 2-3 freely, while Areas 1-3 are weakly connected
(`FracOther = 0.02`).
[`PopulateSpatial()`](https://msetool.openmse.com/reference/PopulateSpatial.md)
fits the movement matrix to reproduce the target distribution at each
age.

### Length

[`PopulateLength()`](https://msetool.openmse.com/reference/PopulateLength.md)
computes mean length-at-age from the fixed von Bertalanffy parameters
using the growth equation, then applies log-normal variation scaled by
`CVatAge = 0.1` to construct an age-length key.

See also
[`LengthModels()`](https://msetool.openmse.com/reference/Length-at-Age-Models.md).

### Weight

[`PopulateWeight()`](https://msetool.openmse.com/reference/PopulateWeight.md)
applies the allometric relationship *W* = `alpha` × *L*^`beta`^ to mean
length-at-age to produce mean weight-at-age.

See also
[`WeightModels()`](https://msetool.openmse.com/reference/Weight-Models.md).

### Natural Mortality

[`PopulateNaturalMortality()`](https://msetool.openmse.com/reference/PopulateNaturalMortality.md)
expands the fixed `M` into a constant natural mortality-at-age array.
Stochastic annual deviates are added using `SD` and `AC` from the `SRR`
slot.

See also
[`NaturalMortalityModels()`](https://msetool.openmse.com/reference/NaturalMortality-Models.md).

### Maturity

[`PopulateMaturity()`](https://msetool.openmse.com/reference/PopulateMaturity.md)
applies the logistic maturity-at-length curve, parameterised by `L50`
and `L50_95`, to the populated length-at-age array to produce a
maturity-at-age array.

See also
[`MaturityModels()`](https://msetool.openmse.com/reference/Maturity-Models.md).

### Fecundity

Because the `Fecundity` slot is empty,
[`PopulateFecundity()`](https://msetool.openmse.com/reference/PopulateFecundity.md)
computes fecundity-at-age as the element-wise product of weight-at-age
and maturity-at-age.

See also
[`FecundityModels()`](https://msetool.openmse.com/reference/Fecundity-Models.md).

### Stock-Recruitment

[`PopulateSRR()`](https://msetool.openmse.com/reference/PopulateSRR.md)
uses the fixed steepness `h = 0.7` and generates a time series of
log-normal recruitment deviates with `SD = 0.4` and autocorrelation
`AC = 0.3`.

See also
[`SRRModels()`](https://msetool.openmse.com/reference/SRRModels.md).

### Depletion

[`PopulateDepletion()`](https://msetool.openmse.com/reference/PopulateDepletion.md)
sets the terminal historical biomass to a fixed 35% of `B0` across all
simulations.

## See also

[AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md),
[ButterfishExStock](https://msetool.openmse.com/reference/ButterfishExStock.md),
[`Stock()`](https://msetool.openmse.com/reference/Stock.md),
[`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md),
[`Populate()`](https://msetool.openmse.com/reference/Populate.md),
[stock](https://msetool.openmse.com/reference/stock-class.md),
[`SetSeasonalR0()`](https://msetool.openmse.com/reference/SetSeasonalR0.md),
[`Spatial()`](https://msetool.openmse.com/reference/Spatial.md)

openMSE Technical Manual: [Example Stock
Objects](https://docs.openmse.com/om-built-in.html#sec-examplestocks)

## Examples

``` r
SeasonalSpatialExStock
#> 
#> ── A `?MSEtool::stock-class()` Object ──
#> 
#> `Name`: "Example Seasonal Spatial Stock"
#> `CommonName`: "Reef Fish"
#> `Species`: "Example species"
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

PopulatedStock <- PopulateStock(
  SeasonalSpatialExStock,
  nYear = 20,
  pYear = 10,
  nSim  = 48,
  seed  = 42
)
```
