# Commercial-Fleet Observation Model

An [obs](https://msetool.openmse.com/reference/obs-class.md) object
representing a fleet-monitored data scenario in which landings,
discards, effort, and a commercial CPUE index are all observed, but no
fishery-independent survey or composition data are available.

## Usage

``` r
CommercialFleetObs
```

## Format

An [obs](https://msetool.openmse.com/reference/obs-class.md) object.
Populated slots:

- **`Landings`**
  ([catchobs](https://msetool.openmse.com/reference/catchobs-class.md)):
  reported landings with CV in `[0.05, 0.15]` and a positive bias in
  `[1.00, 1.15]`, reflecting some misreporting.

- **`Discards`**
  ([catchobs](https://msetool.openmse.com/reference/catchobs-class.md)):
  estimated discards with CV in `[0.20, 0.40]` and bias in
  `[0.80, 1.20]`, capturing the greater uncertainty in at-sea discard
  estimation.

- **`Effort`**
  ([effortobs](https://msetool.openmse.com/reference/effortobs-class.md)):
  vessel-days from logbooks with CV in `[0.02, 0.08]` and near-unbiased
  reporting `[0.95, 1.05]`.

- **`CPUE`**
  ([indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)):
  standardised commercial CPUE with CV in `[0.15, 0.25]` and
  autocorrelation in `[0.0, 0.3]`.

Empty slots (no data simulated): `Survey`, `LandingsAtAge`,
`DiscardsAtAge`, `LandingsAtSize`, `DiscardsAtSize`.

## See also

[obs](https://msetool.openmse.com/reference/obs-class.md),
[`Obs()`](https://msetool.openmse.com/reference/Obs.md),
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md),
[`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md),
[`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md),
[CatchAndSurveyObs](https://msetool.openmse.com/reference/CatchAndSurveyObs.md),
[AgeStructuredObs](https://msetool.openmse.com/reference/AgeStructuredObs.md),
[LengthStructuredObs](https://msetool.openmse.com/reference/LengthStructuredObs.md),
[DataRichObs](https://msetool.openmse.com/reference/DataRichObs.md)

openMSE Technical Manual: [Example Obs
Objects](https://docs.openmse.com/om-built-in.html#sec-exampleobs)

Other obs-examples:
[`AgeStructuredObs`](https://msetool.openmse.com/reference/AgeStructuredObs.md),
[`CatchAndSurveyObs`](https://msetool.openmse.com/reference/CatchAndSurveyObs.md),
[`DataRichObs`](https://msetool.openmse.com/reference/DataRichObs.md),
[`LengthStructuredObs`](https://msetool.openmse.com/reference/LengthStructuredObs.md)

## Examples

``` r
CommercialFleetObs
#> 
#> ── An `?MSEtool::obs-class()` Object ──
#> 
#> `Name`: "CommercialFleetObs"
#> 
#> `LifeHistory`: not specified
#> `Exploitation`: not specified
#> `Effort`: an `?MSEtool::EffortObs()` Object
#> `Landings`: a `?MSEtool::CatchObs()` Object
#> `Discards`: a `?MSEtool::CatchObs()` Object
#> `CPUE`: an `?MSEtool::IndicesObs()` Object
#> `Survey`: not specified
#> `LandingsAtAge`: not specified
#> `DiscardsAtAge`: not specified
#> `LandingsAtSize`: not specified
#> `DiscardsAtSize`: not specified
#> `SurveyAtAge`: not specified
#> `SurveyAtSize`: not specified
Effort(CommercialFleetObs)
#> 
#> ── A  `?MSEtool::effortobs-class()` Object ──
#> 
#> `CV`: 0.02 and 0.08
#> `Error`: not specified
#> `Bias`: 0.95 and 1.05
#> `Years`: not specified
#> `Units`: not specified
#> `Ref`: not specified
#> `DataCV`: not specified
#> `ByArea`: FALSE
CPUE(CommercialFleetObs)
#> 
#> ── A  `?MSEtool::indicesobs-class()` Object ──
#> 
#> `CV`: 0.15 and 0.25
#> `Error`: not specified
#> `Beta`: not specified
#> `AC`: 0 and 0.3
#> `Years`: not specified
#> `Areas`: not specified
#> `Units`: not specified
#> `Selectivity`: not specified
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
