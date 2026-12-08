# Butterfish Example Stock

An example [stock](https://msetool.openmse.com/reference/stock-class.md)
object representing a Butterfish (*Peprilus triacanthus*) stock. This is
a short-lived, fast-growing forage species with high natural mortality
and wide uncertainty on recruitment and maturity. See also
[AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md)
for a contrasting long-lived, slow-growing example.

## Usage

``` r
ButterfishExStock
```

## Format

A [stock](https://msetool.openmse.com/reference/stock-class.md) object
with the following slots populated:

- `Name`: `"Example Butterfish Stock"`.

- `CommonName`: `"Butterfish"`.

- `Species`: `"Peprilus triacanthus"`.

- `Ages`: An [`Ages()`](https://msetool.openmse.com/reference/Ages.md)
  object with `MaxAge = 8`.

- `Length`: A
  [`Length()`](https://msetool.openmse.com/reference/Length.md) object
  with von Bertalanffy parameters — `Linf` (38–42 cm), `K` (0.16–0.24
  yr^-1^), `t0` (-0.032 to -0.028 yr) — and `CVatAge` (0.1–0.15).

- `Weight`: A
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md) object
  with allometric parameters `alpha = 1.59e-05` and `beta = 3.1`.

- `NaturalMortality`: A
  [`NaturalMortality()`](https://msetool.openmse.com/reference/NaturalMortality.md)
  object with `M` = 0.7–0.9 yr^-1^.

- `Maturity`: A
  [`Maturity()`](https://msetool.openmse.com/reference/Maturity.md)
  object with logistic maturity-at-length parameters `L50` (4.5–10.2 cm)
  and `L50_95` (1–8 cm). The wide ranges reflect substantial uncertainty
  in maturity schedule.

- `Fecundity`: An empty
  [`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md)
  object; fecundity-at-age is computed internally during population (see
  Details).

- `SRR`: A [`SRR()`](https://msetool.openmse.com/reference/SRR.md)
  object with Beverton-Holt steepness `h` (0.4–0.8), unfished
  recruitment `R0 = 1000`, recruitment variability `SD` (0.7–1.1), and
  autocorrelation `AC` (0.1–0.9). The high `SD` reflects the
  characteristically variable recruitment of forage species.

- `Spatial`: A
  [`Spatial()`](https://msetool.openmse.com/reference/Spatial.md) object
  with `UnfishedDist` (0.095–0.105), `ProbStaying` (0.4–0.6), and
  `RelativeSize` (0.095–0.105).

- `Depletion`: A
  [`Depletion()`](https://msetool.openmse.com/reference/Depletion.md)
  object with current biomass sampled from 5–60% of `B0`.

- `nYear`, `pYear`, `nSim`, `CurrentYear`, `Years`, `Seasons`: Set by
  [`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md).

- `Misc`: Empty list for user-defined information.

- `Log`: Internal list for tracking object state.

## Details

Two-element numeric vectors in the slot descriptions above are uniform
bounds.
[`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md)
samples from these bounds across simulations and expands the results
into `[nSim x nAge x nYear]` arrays. The sections below describe what
each component-level `Populate*()` function produces.

### Ages

[`CalcAgeClasses()`](https://msetool.openmse.com/reference/CalcAgeClasses.md)
generates the age vector `Ages@Classes` (`0:8`), which is used as the
age dimension in all subsequent arrays.

### Length

[`PopulateLength()`](https://msetool.openmse.com/reference/PopulateLength.md)
samples `Linf`, `K`, and `t0` independently for each simulation from
uniform distributions defined by the bounds, then computes mean
length-at-age using the von Bertalanffy growth equation. `CVatAge` is
expanded across simulations and, when `ALK = TRUE`, an age–length key is
constructed.

### Weight

[`PopulateWeight()`](https://msetool.openmse.com/reference/PopulateWeight.md)
applies the allometric relationship *W* = `alpha` × *L*^`beta`^ to the
mean length-at-age array to produce mean weight-at-age. An age–weight
key is optionally constructed when `AWK = TRUE`.

### Natural Mortality

[`PopulateNaturalMortality()`](https://msetool.openmse.com/reference/PopulateNaturalMortality.md)
samples `M` for each simulation from the uniform prior and expands the
result into a natural mortality-at-age array. Stochastic annual deviates
are then added. The high `M` range (0.7–0.9 yr^-1^) is consistent with
the short lifespan of this species.

### Maturity

[`PopulateMaturity()`](https://msetool.openmse.com/reference/PopulateMaturity.md)
applies the logistic maturity-at-length curve, parameterised by `L50`
and `L50_95`, to the populated length-at-age array to produce a
maturity-at-age array. The wide priors on both parameters result in high
inter-simulation variability in the maturity schedule.

### Fecundity

Because the `Fecundity` slot is empty,
[`PopulateFecundity()`](https://msetool.openmse.com/reference/PopulateFecundity.md)
computes fecundity-at-age as the element-wise product of weight-at-age
and maturity-at-age, representing spawning output per individual.

### Stock–Recruitment

[`PopulateSRR()`](https://msetool.openmse.com/reference/PopulateSRR.md)
samples `h` for each simulation from the uniform prior and generates a
time series of log-normal recruitment deviates with standard deviation
`SD` and autocorrelation `AC`. The high `SD` (0.7–1.1) produces strongly
variable recruitment, typical of forage fish.

### Spatial

[`PopulateSpatial()`](https://msetool.openmse.com/reference/PopulateSpatial.md)
samples `UnfishedDist`, `ProbStaying`, and `RelativeSize` for each
simulation and uses them to construct a full inter-area movement matrix,
then expands all spatial arrays across simulations and years. The
moderate `ProbStaying` (0.4–0.6) allows substantial mixing between the
two areas.

### Depletion

[`PopulateDepletion()`](https://msetool.openmse.com/reference/PopulateDepletion.md)
samples current biomass depletion relative to `B0` for each simulation
from the uniform prior, setting the initial conditions of the operating
model.

## See also

[AlbacoreExStock](https://msetool.openmse.com/reference/AlbacoreExStock.md),
[`SeasonalSpatialExStock()`](https://msetool.openmse.com/reference/SeasonalSpatialExStock.md),
[`Stock()`](https://msetool.openmse.com/reference/Stock.md),
[`PopulateStock()`](https://msetool.openmse.com/reference/PopulateStock.md),
[`Populate()`](https://msetool.openmse.com/reference/Populate.md),
[stock](https://msetool.openmse.com/reference/stock-class.md)

openMSE Technical Manual: [Example Stock
Objects](https://docs.openmse.com/om-built-in.html#sec-examplestocks)

## Examples

``` r
ButterfishExStock
#> 
#> ── A `?MSEtool::stock-class()` Object ──
#> 
#> `Name`: "Example Butterfish Stock"
#> `CommonName`: "Butterfish"
#> `Species`: "Peprilus triacanthus"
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
  ButterfishExStock,
  nYear = 50,
  pYear = 30,
  nSim = 48,
  seed = 42
)
```
