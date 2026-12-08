# Albacore Example Stock

An example [stock](https://msetool.openmse.com/reference/stock-class.md)
object representing an Albacore tuna (*Thunnus alalunga*) stock. This is
a long-lived, slow-growing, large pelagic species with low natural
mortality. See also
[ButterfishExStock](https://msetool.openmse.com/reference/ButterfishExStock.md)
for a contrasting short-lived, fast-growing example.

## Usage

``` r
AlbacoreExStock
```

## Format

A [stock](https://msetool.openmse.com/reference/stock-class.md) object
with the following slots populated:

- `Name`: `"Example Albacore Stock"`.

- `CommonName`: `"Albacore"`.

- `Species`: `"Thunnus alalunga"`.

- `Ages`: An [`Ages()`](https://msetool.openmse.com/reference/Ages.md)
  object with `MaxAge = 20` years.

- `Length`: A
  [`Length()`](https://msetool.openmse.com/reference/Length.md) object
  with von Bertalanffy parameters — `Linf` (121–135 cm), `K` (0.16–0.22
  yr^-1^), `t0` (-1.86 to -1.41 yr) — and `CVatAge` (0.1–0.15).

- `Weight`: A
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md) object
  with allometric parameters `alpha = 1.34e-05` and `beta = 3.106`.

- `NaturalMortality`: A
  [`NaturalMortality()`](https://msetool.openmse.com/reference/NaturalMortality.md)
  object with `M` = 0.35–0.45 yr^-1^.

- `Maturity`: A
  [`Maturity()`](https://msetool.openmse.com/reference/Maturity.md)
  object with logistic maturity-at-length parameters `L50` (81–91 cm)
  and `L50_95` (10–12 cm).

- `Fecundity`: An empty
  [`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md)
  object; fecundity-at-age is computed internally during population (see
  Details).

- `SRR`: A [`SRR()`](https://msetool.openmse.com/reference/SRR.md)
  object with Beverton-Holt steepness `h` (0.65–0.85), unfished
  recruitment `R0 = 1000`, recruitment variability `SD` (0.15–0.3), and
  autocorrelation `AC` (0.1–0.9).

- `Spatial`: A
  [`Spatial()`](https://msetool.openmse.com/reference/Spatial.md) object
  with `UnfishedDist` (0.095–0.105), `ProbStaying` (0.8–0.9), and
  `RelativeSize` (0.095–0.105).

- `Depletion`: A
  [`Depletion()`](https://msetool.openmse.com/reference/Depletion.md)
  object with current biomass sampled from 5–60% of `B0`.

- `nYear`, `pYear`, `nSim`, `CurrentYear`, `Years`, `Seasons`: Set by
  [`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md).

- `Misc`: Empty list for user-defined information.

- `Log`: Internal list for tracking object state.

Two-element numeric vectors in the slot descriptions above are uniform
bounds.
[`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md)
samples from these bounds across simulations and expands the results
into `[nSim x nAge x nYear]` arrays. The sections below describe what
each component-level `Populate*()` function produces.

### Ages

[`CalcAgeClasses()`](https://msetool.openmse.com/reference/CalcAgeClasses.md)
generates the integer age vector `Ages@Classes` (`0:20`), which is used
as the age dimension in all subsequent arrays.

### Length

[`PopulateLength()`](https://msetool.openmse.com/reference/PopulateLength.md)
samples `Linf`, `K`, and `t0` independently for each simulation from
uniform distributions defined by the bounds, then computes mean
length-at-age using the von Bertalanffy growth equation. `CVatAge` is
expanded across simulations and, when `ALK = TRUE`, an age–length key is
constructed.

See also
[`LengthModels()`](https://msetool.openmse.com/reference/Length-at-Age-Models.md).

### Weight

[`PopulateWeight()`](https://msetool.openmse.com/reference/PopulateWeight.md)
applies the allometric relationship *W* = `alpha` × *L*^`beta`^ to the
mean length-at-age array to produce mean weight-at-age. An age–weight
key is optionally constructed when `AWK = TRUE`.

See also
[`WeightModels()`](https://msetool.openmse.com/reference/Weight-Models.md).

### Natural Mortality

[`PopulateNaturalMortality()`](https://msetool.openmse.com/reference/PopulateNaturalMortality.md)
samples `M` for each simulation from the uniform bounds and expands the
result into a natural mortality-at-age array. Stochastic annual deviates
are then added.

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
and maturity-at-age, representing spawning output per individual.

See also
[`FecundityModels()`](https://msetool.openmse.com/reference/Fecundity-Models.md).

### Stock–Recruitment

[`PopulateSRR()`](https://msetool.openmse.com/reference/PopulateSRR.md)
samples `h` for each simulation from the uniform prior and generates a
time series of log-normal recruitment deviates with standard deviation
`SD` and autocorrelation `AC`.

### Spatial

[`PopulateSpatial()`](https://msetool.openmse.com/reference/PopulateSpatial.md)
samples `UnfishedDist`, `ProbStaying`, and `RelativeSize` for each
simulation and uses them to construct a full inter-area movement matrix,
then expands all spatial arrays across simulations and years. The
relatively high `ProbStaying` (0.8–0.9) reflects low connectivity
between the two areas.

See also
[`SRRModels()`](https://msetool.openmse.com/reference/SRRModels.md).

### Depletion

[`PopulateDepletion()`](https://msetool.openmse.com/reference/PopulateDepletion.md)
samples current biomass depletion relative to `B0` for each simulation
from the uniform prior, setting the initial conditions of the operating
model.

## See also

[ButterfishExStock](https://msetool.openmse.com/reference/ButterfishExStock.md),
[`SeasonalSpatialExStock()`](https://msetool.openmse.com/reference/SeasonalSpatialExStock.md),
[`Stock()`](https://msetool.openmse.com/reference/Stock.md),
[`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md),
[`Populate()`](https://msetool.openmse.com/reference/Populate.md),
[stock](https://msetool.openmse.com/reference/stock-class.md)

openMSE Technical Manual: [Example Stock
Objects](https://docs.openmse.com/om-built-in.html#sec-examplestocks)

## Examples

``` r
AlbacoreExStock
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

PopulatedStock <- PopulateStock(
  AlbacoreExStock,
  nYear = 50,
  pYear = 30,
  nSim = 48,
  seed = 42
)
```
