# Data-Rich Observation Model

An [obs](https://msetool.openmse.com/reference/obs-class.md) object
representing a fully observed scenario in which all data types are
available: landings, discards, fishing effort, a commercial CPUE index,
a fishery-independent survey, and both age- and length-composition
samples from landed and discarded fish.

## Usage

``` r
DataRichObs
```

## Format

An [obs](https://msetool.openmse.com/reference/obs-class.md) object with
all slots populated:

- **`Landings`**
  ([catchobs](https://msetool.openmse.com/reference/catchobs-class.md)):
  precisely reported landings with CV in `[0.03, 0.08]` and
  near-unbiased reporting `[0.98, 1.02]`, reflecting well-monitored
  logbook compliance.

- **`Discards`**
  ([catchobs](https://msetool.openmse.com/reference/catchobs-class.md)):
  observer-estimated discards with CV in `[0.10, 0.20]` and bias in
  `[0.90, 1.10]`.

- **`Effort`**
  ([effortobs](https://msetool.openmse.com/reference/effortobs-class.md)):
  electronically monitored vessel-days with CV in `[0.02, 0.05]` and
  negligible bias `[0.98, 1.02]`.

- **`CPUE`**
  ([indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)):
  logbook-derived standardised CPUE with CV in `[0.10, 0.20]` and mild
  autocorrelation `[0.0, 0.2]`.

- **`Survey`**
  ([indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)):
  annual spawning-biomass survey with CV in `[0.08, 0.15]` and
  negligible autocorrelation `[0.0, 0.1]`.

- **`LandingsAtAge`**
  ([compobs](https://msetool.openmse.com/reference/compobs-class.md)):
  stratified port-sampling age compositions of landed fish. Nominal
  sample size `[300, 500]`; ESS `[80, 150]`; `Theta` in `[0.6, 1.0]`.

- **`DiscardsAtAge`**
  ([compobs](https://msetool.openmse.com/reference/compobs-class.md)):
  observer age samples from discarded fish. Nominal sample size
  `[150, 250]`; ESS `[50, 100]`; `Theta` in `[0.5, 0.9]`.

- **`LandingsAtSize`**
  ([compobs](https://msetool.openmse.com/reference/compobs-class.md)):
  dockside length-composition samples from landed fish. Nominal sample
  size `[400, 700]`; ESS `[100, 180]`; `Theta` in `[0.6, 1.0]`.

- **`DiscardsAtSize`**
  ([compobs](https://msetool.openmse.com/reference/compobs-class.md)):
  observer-measured length compositions from discarded fish. Nominal
  sample size `[200, 350]`; ESS `[60, 120]`; `Theta` in `[0.5, 0.9]`.

## See also

[obs](https://msetool.openmse.com/reference/obs-class.md),
[`Obs()`](https://msetool.openmse.com/reference/Obs.md),
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md),
[`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md),
[`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md),
[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md),
[CatchAndSurveyObs](https://msetool.openmse.com/reference/CatchAndSurveyObs.md),
[CommercialFleetObs](https://msetool.openmse.com/reference/CommercialFleetObs.md),
[AgeStructuredObs](https://msetool.openmse.com/reference/AgeStructuredObs.md),
[LengthStructuredObs](https://msetool.openmse.com/reference/LengthStructuredObs.md)

openMSE Technical Manual: [Example Obs
Objects](https://docs.openmse.com/om-built-in.html#sec-exampleobs)

Other obs-examples:
[`AgeStructuredObs`](https://msetool.openmse.com/reference/AgeStructuredObs.md),
[`CatchAndSurveyObs`](https://msetool.openmse.com/reference/CatchAndSurveyObs.md),
[`CommercialFleetObs`](https://msetool.openmse.com/reference/CommercialFleetObs.md),
[`LengthStructuredObs`](https://msetool.openmse.com/reference/LengthStructuredObs.md)

## Examples

``` r
DataRichObs
#> 
#> ── An `?MSEtool::obs-class()` Object ──
#> 
#> `Name`: "DataRichObs"
#> 
#> `LifeHistory`: not specified
#> `Exploitation`: not specified
#> `Effort`: an `?MSEtool::EffortObs()` Object
#> `Landings`: a `?MSEtool::CatchObs()` Object
#> `Discards`: a `?MSEtool::CatchObs()` Object
#> `CPUE`: an `?MSEtool::IndicesObs()` Object
#> `Survey`: an `?MSEtool::IndicesObs()` Object
#> `LandingsAtAge`: a `?MSEtool::CompObs()` Object
#> `DiscardsAtAge`: a `?MSEtool::CompObs()` Object
#> `LandingsAtSize`: a `?MSEtool::CompObs()` Object
#> `DiscardsAtSize`: a `?MSEtool::CompObs()` Object
#> `SurveyAtAge`: not specified
#> `SurveyAtSize`: not specified
Survey(DataRichObs)
#> 
#> ── A  `?MSEtool::indicesobs-class()` Object ──
#> 
#> `CV`: 0.08 and 0.15
#> `Error`: not specified
#> `Beta`: not specified
#> `AC`: 0 and 0.1
#> `Years`: not specified
#> `Areas`: not specified
#> `Units`: not specified
#> `Selectivity`: "SBiomass"
#> `Type`: not specified
#> `Ref`: not specified
#> `DataCV`: not specified
#> `Efficiency`: not specified
#> `qInc`: not specified
#> `TruncSD`: 3
#> 
#> `MaxGap`: not specified
#> `Stats`: not specified
LandingsAtAge(DataRichObs)
#> 
#> ── A  `?MSEtool::compobs-class()` Object ──
#> 
#> `SampleSize`: 300 and 500
#> `ESS`: 80 and 150
#> `Theta`: 0.6 and 1
#> `Years`: not specified
#> `Shift`: not specified
#> `MaxGap`: not specified
#> `Joint`: FALSE
#> `ByArea`: FALSE
DiscardsAtSize(DataRichObs)
#> 
#> ── A  `?MSEtool::compobs-class()` Object ──
#> 
#> `SampleSize`: 200 and 350
#> `ESS`: 60 and 120
#> `Theta`: 0.5 and 0.9
#> `Years`: not specified
#> `Shift`: not specified
#> `MaxGap`: not specified
#> `Joint`: FALSE
#> `ByArea`: FALSE
```
