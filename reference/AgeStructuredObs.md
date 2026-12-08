# Age-Structured Observation Model

An [obs](https://msetool.openmse.com/reference/obs-class.md) object
representing a data-moderate scenario suitable for age-structured stock
assessment. Landings, dicards, a fishery-independent survey, and annual
age-composition samples from both landed and discarded fish are
simulated.

## Usage

``` r
AgeStructuredObs
```

## Format

An [obs](https://msetool.openmse.com/reference/obs-class.md) object.
Populated slots:

- **`Landings`**
  ([catchobs](https://msetool.openmse.com/reference/catchobs-class.md)):
  precisely reported landings with CV in `[0.05, 0.10]` and
  near-unbiased reporting `[0.95, 1.05]`.

- **`Discards`**
  ([catchobs](https://msetool.openmse.com/reference/catchobs-class.md)):
  less precisely reported discards with CV in `[0.15, 0.25]` and
  near-unbiased reporting `[0.95, 1.05]`.

- **`Survey`**
  ([indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)):
  annual survey targeting spawning biomass with CV in `[0.10, 0.20]` and
  negligible autocorrelation `[0.0, 0.1]`.

- **`LandingsAtAge`**
  ([compobs](https://msetool.openmse.com/reference/compobs-class.md)):
  age-composition samples of landed fish from a port-sampling programme.
  Nominal sample size `[200, 400]` fish per year; ESS `[50, 100]`
  reflecting within-trip clustering; Dirichlet-Multinomial dispersion
  `Theta` in `[0.5, 1.0]`.

- **`DiscardsAtAge`**
  ([compobs](https://msetool.openmse.com/reference/compobs-class.md)):
  age-composition samples of discarded fish from at-sea observers.
  Nominal sample size `[100, 200]`; ESS `[30, 80]`; `Theta` in
  `[0.4, 0.8]`, reflecting higher uncertainty relative to port sampling.

Empty slots (no data simulated): `Effort`, `CPUE`, `LandingsAtSize`,
`DiscardsAtSize`.

## See also

[obs](https://msetool.openmse.com/reference/obs-class.md),
[`Obs()`](https://msetool.openmse.com/reference/Obs.md),
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md),
[`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md),
[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md),
[CatchAndSurveyObs](https://msetool.openmse.com/reference/CatchAndSurveyObs.md),
[CommercialFleetObs](https://msetool.openmse.com/reference/CommercialFleetObs.md),
[LengthStructuredObs](https://msetool.openmse.com/reference/LengthStructuredObs.md),
[DataRichObs](https://msetool.openmse.com/reference/DataRichObs.md)

openMSE Technical Manual: [Example Obs
Objects](https://docs.openmse.com/om-built-in.html#sec-exampleobs)

Other obs-examples:
[`CatchAndSurveyObs`](https://msetool.openmse.com/reference/CatchAndSurveyObs.md),
[`CommercialFleetObs`](https://msetool.openmse.com/reference/CommercialFleetObs.md),
[`DataRichObs`](https://msetool.openmse.com/reference/DataRichObs.md),
[`LengthStructuredObs`](https://msetool.openmse.com/reference/LengthStructuredObs.md)

## Examples

``` r
AgeStructuredObs
#> 
#> ── An `?MSEtool::obs-class()` Object ──
#> 
#> `Name`: "AgeStructuredObs"
#> 
#> `LifeHistory`: not specified
#> `Exploitation`: not specified
#> `Effort`: not specified
#> `Landings`: a `?MSEtool::CatchObs()` Object
#> `Discards`: a `?MSEtool::CatchObs()` Object
#> `CPUE`: not specified
#> `Survey`: an `?MSEtool::IndicesObs()` Object
#> `LandingsAtAge`: a `?MSEtool::CompObs()` Object
#> `DiscardsAtAge`: a `?MSEtool::CompObs()` Object
#> `LandingsAtSize`: not specified
#> `DiscardsAtSize`: not specified
#> `SurveyAtAge`: not specified
#> `SurveyAtSize`: not specified
LandingsAtAge(AgeStructuredObs)
#> 
#> ── A  `?MSEtool::compobs-class()` Object ──
#> 
#> `SampleSize`: 200 and 400
#> `ESS`: 50 and 100
#> `Theta`: 0.5 and 1
#> `Years`: not specified
#> `Shift`: not specified
#> `MaxGap`: not specified
#> `Joint`: FALSE
#> `ByArea`: FALSE
DiscardsAtAge(AgeStructuredObs)
#> 
#> ── A  `?MSEtool::compobs-class()` Object ──
#> 
#> `SampleSize`: 100 and 200
#> `ESS`: 30 and 80
#> `Theta`: 0.4 and 0.8
#> `Years`: not specified
#> `Shift`: not specified
#> `MaxGap`: not specified
#> `Joint`: FALSE
#> `ByArea`: FALSE
```
