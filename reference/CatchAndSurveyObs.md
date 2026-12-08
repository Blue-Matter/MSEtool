# Catch-and-Survey Observation Model

An [obs](https://msetool.openmse.com/reference/obs-class.md) object
representing a moderate data scenario combining reported landings with a
fishery-independent survey index. No effort, CPUE, or composition data
are simulated.

## Usage

``` r
CatchAndSurveyObs
```

## Format

An [obs](https://msetool.openmse.com/reference/obs-class.md) object.
Populated slots:

- **`Landings`**
  ([catchobs](https://msetool.openmse.com/reference/catchobs-class.md)):
  reported landings with CV in `[0.10, 0.25]` and multiplicative bias in
  `[0.80, 1.00]`, capturing moderate reporting uncertainty with a
  tendency toward under-reporting.

- **`Survey`**
  ([indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)):
  fishery-independent index assuming biomass-proportional selectivity,
  with CV in `[0.15, 0.30]` and autocorrelation in `[0.0, 0.2]`.

Empty slots (no data simulated): `Effort`, `Discards`, `CPUE`,
`LandingsAtAge`, `DiscardsAtAge`, `LandingsAtSize`, `DiscardsAtSize`.

`CatchAndSurveyObs` represents a stock for which total catch is reported
and a survey provides a relative abundance index, but finer-scale data
(effort, CPUE, age or length compositions) are unavailable.

## See also

[obs](https://msetool.openmse.com/reference/obs-class.md),
[`Obs()`](https://msetool.openmse.com/reference/Obs.md),
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md),
[`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md),
[CommercialFleetObs](https://msetool.openmse.com/reference/CommercialFleetObs.md),
[AgeStructuredObs](https://msetool.openmse.com/reference/AgeStructuredObs.md),
[LengthStructuredObs](https://msetool.openmse.com/reference/LengthStructuredObs.md),
[DataRichObs](https://msetool.openmse.com/reference/DataRichObs.md)

openMSE Technical Manual: [Example Obs
Objects](https://docs.openmse.com/om-built-in.html#sec-exampleobs)

Other obs-examples:
[`AgeStructuredObs`](https://msetool.openmse.com/reference/AgeStructuredObs.md),
[`CommercialFleetObs`](https://msetool.openmse.com/reference/CommercialFleetObs.md),
[`DataRichObs`](https://msetool.openmse.com/reference/DataRichObs.md),
[`LengthStructuredObs`](https://msetool.openmse.com/reference/LengthStructuredObs.md)

## Examples

``` r
CatchAndSurveyObs
#> 
#> ── An `?MSEtool::obs-class()` Object ──
#> 
#> `Name`: "CatchAndSurveyObs"
#> 
#> `LifeHistory`: not specified
#> `Exploitation`: not specified
#> `Effort`: not specified
#> `Landings`: a `?MSEtool::CatchObs()` Object
#> `Discards`: not specified
#> `CPUE`: not specified
#> `Survey`: an `?MSEtool::IndicesObs()` Object
#> `LandingsAtAge`: not specified
#> `DiscardsAtAge`: not specified
#> `LandingsAtSize`: not specified
#> `DiscardsAtSize`: not specified
#> `SurveyAtAge`: not specified
#> `SurveyAtSize`: not specified
Landings(CatchAndSurveyObs)
#> 
#> ── A  `?MSEtool::catchobs-class()` Object ──
#> 
#> `CV`: 0.1 and 0.25
#> `Error`: not specified
#> `Bias`: 0.8 and 1
#> `Years`: not specified
#> `Units`: not specified
#> `Ref`: not specified
#> `DataCV`: not specified
#> `ByArea`: FALSE
Survey(CatchAndSurveyObs)
#> 
#> ── A  `?MSEtool::indicesobs-class()` Object ──
#> 
#> `CV`: 0.15 and 0.3
#> `Error`: not specified
#> `Beta`: not specified
#> `AC`: 0 and 0.2
#> `Years`: not specified
#> `Areas`: not specified
#> `Units`: not specified
#> `Selectivity`: "Biomass"
#> `Type`: not specified
#> `Ref`: not specified
#> `DataCV`: not specified
#> `Efficiency`: not specified
#> `qInc`: not specified
#> `TruncSD`: 3
#> 
#> `MaxGap`: not specified
#> `Stats`: not specified
```
