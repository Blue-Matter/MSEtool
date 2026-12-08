# Length-Structured Observation Model

An [obs](https://msetool.openmse.com/reference/obs-class.md) object
representing a data-moderate scenario suitable for length-based stock
assessment. Landings, discards, a fishery-independent survey, and annual
length-composition samples from both landed and discarded fish are
simulated.

## Usage

``` r
LengthStructuredObs
```

## Format

An [obs](https://msetool.openmse.com/reference/obs-class.md) object.
Populated slots:

- **`Landings`**
  ([catchobs](https://msetool.openmse.com/reference/catchobs-class.md)):
  reported landings with CV in `[0.10, 0.20]` and slight
  negative-to-neutral bias `[0.90, 1.05]`.

- **`Discards`**
  ([catchobs](https://msetool.openmse.com/reference/catchobs-class.md)):
  less precisely reported discards with CV in `[0.15, 0.25]` and
  near-unbiased reporting `[0.95, 1.05]`.

- **`Survey`**
  ([indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)):
  survey index assuming biomass-proportional selectivity, with CV in
  `[0.15, 0.30]` and autocorrelation in `[0.0, 0.2]`.

- **`LandingsAtSize`**
  ([compobs](https://msetool.openmse.com/reference/compobs-class.md)):
  length-composition samples of landed fish from dockside measurements.
  Nominal sample size `[300, 600]` fish per year; ESS `[60, 120]`
  reflecting within-haul length clustering; `Theta` in `[0.5, 1.0]`.

- **`DiscardsAtSize`**
  ([compobs](https://msetool.openmse.com/reference/compobs-class.md)):
  length-composition samples of discarded fish from at-sea observers.
  Nominal sample size `[150, 300]`; ESS `[40, 80]`; `Theta` in
  `[0.4, 0.8]`.

Empty slots (no data simulated): `Effort`, `CPUE`, `LandingsAtAge`,
`DiscardsAtAge`.

## See also

[obs](https://msetool.openmse.com/reference/obs-class.md),
[`Obs()`](https://msetool.openmse.com/reference/Obs.md),
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md),
[`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md),
[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md),
[CatchAndSurveyObs](https://msetool.openmse.com/reference/CatchAndSurveyObs.md),
[CommercialFleetObs](https://msetool.openmse.com/reference/CommercialFleetObs.md),
[AgeStructuredObs](https://msetool.openmse.com/reference/AgeStructuredObs.md),
[DataRichObs](https://msetool.openmse.com/reference/DataRichObs.md)

openMSE Technical Manual: [Example Obs
Objects](https://docs.openmse.com/om-built-in.html#sec-exampleobs)

Other obs-examples:
[`AgeStructuredObs`](https://msetool.openmse.com/reference/AgeStructuredObs.md),
[`CatchAndSurveyObs`](https://msetool.openmse.com/reference/CatchAndSurveyObs.md),
[`CommercialFleetObs`](https://msetool.openmse.com/reference/CommercialFleetObs.md),
[`DataRichObs`](https://msetool.openmse.com/reference/DataRichObs.md)

## Examples

``` r
LengthStructuredObs
#> 
#> ── An `?MSEtool::obs-class()` Object ──
#> 
#> `Name`: "LengthStructuredObs"
#> 
#> `LifeHistory`: not specified
#> `Exploitation`: not specified
#> `Effort`: not specified
#> `Landings`: a `?MSEtool::CatchObs()` Object
#> `Discards`: a `?MSEtool::CatchObs()` Object
#> `CPUE`: not specified
#> `Survey`: an `?MSEtool::IndicesObs()` Object
#> `LandingsAtAge`: not specified
#> `DiscardsAtAge`: not specified
#> `LandingsAtSize`: a `?MSEtool::CompObs()` Object
#> `DiscardsAtSize`: a `?MSEtool::CompObs()` Object
#> `SurveyAtAge`: not specified
#> `SurveyAtSize`: not specified
LandingsAtSize(LengthStructuredObs)
#> 
#> ── A  `?MSEtool::compobs-class()` Object ──
#> 
#> `SampleSize`: 300 and 600
#> `ESS`: 60 and 120
#> `Theta`: 0.5 and 1
#> `Years`: not specified
#> `Shift`: not specified
#> `MaxGap`: not specified
#> `Joint`: FALSE
#> `ByArea`: FALSE
DiscardsAtSize(LengthStructuredObs)
#> 
#> ── A  `?MSEtool::compobs-class()` Object ──
#> 
#> `SampleSize`: 150 and 300
#> `ESS`: 40 and 80
#> `Theta`: 0.4 and 0.8
#> `Years`: not specified
#> `Shift`: not specified
#> `MaxGap`: not specified
#> `Joint`: FALSE
#> `ByArea`: FALSE
```
