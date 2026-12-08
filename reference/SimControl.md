# Simulation Control Options

Constructs a named list of optional-calculation switches for
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md). Pass
the result to the `control` argument of
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) to
toggle which computations are performed.

## Usage

``` r
SimControl(
  DynamicUnfished = TRUE,
  RefLandings = FALSE,
  RefRemovals = FALSE,
  ConditionObs = TRUE,
  EstimateBeta = FALSE,
  GenerateData = TRUE,
  MSYRefs = TRUE,
  MSYRefsCpp = TRUE,
  RefPoints = TRUE,
  MGT = TRUE,
  BLow = FALSE,
  CalcCatchAtSize = NA,
  CalcCatchAtSizeCpp = TRUE,
  DataCV = 0.2,
  CompRecentYears = 10,
  CompShift = c("AR1", "constant"),
  ...
)
```

## Arguments

- DynamicUnfished:

  Logical. Calculate the dynamic unfished population dynamics? Default
  `TRUE`.

- RefLandings:

  Logical. Calculate reference yield based on landings? Computationally
  expensive. Default `FALSE`.

- RefRemovals:

  Logical. Calculate reference yield based on total removals (landings +
  discards)? Default `FALSE`.

- ConditionObs:

  Logical. Condition the observation model on historical fishery data?
  Default `TRUE`.

- EstimateBeta:

  Logical. Estimate the index hyperstability/ hyperdepletion parameter
  `Beta` by regression when conditioning on real data (see
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md))?
  Default `FALSE`. If `FALSE`, `Beta` is fixed at `1` unless the user
  already supplied a value for that index. If `TRUE`, `Beta` is
  estimated per simulation; see
  [`EstimateBeta()`](https://msetool.openmse.com/reference/EstimateBeta.md)
  and `Index_Obs@Misc$BetaFit` for diagnostics.

- GenerateData:

  Logical. Generate historical fishery data from the observation model?
  Default `TRUE`.

- MSYRefs:

  Logical. Calculate MSY-based reference points (see
  [`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md))?
  Numerically optimizes apical F per simulation, so cost scales with
  `nSim`; use `parallel = TRUE` in
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) for
  large `nSim`. Default `TRUE`.

- MSYRefsCpp:

  Logical. Use the C++ implementation of the MSY reference point
  calculation instead of the R implementation
  ([`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md))?
  Default `TRUE`.

- RefPoints:

  Logical. Calculate F0.1, Fmax, Fx%SPR, Fmed, Fcrash and SPRcrash
  reference points (see
  [`CalcRefPoints()`](https://msetool.openmse.com/reference/CalcRefPoints.md))?
  Default `TRUE`.

- MGT:

  Logical. Calculate mean generation time (see
  [`CalcMGT()`](https://msetool.openmse.com/reference/CalcMGT.md))?
  Default `TRUE`.

- BLow:

  Logical. Calculate the `BLow` rebuilding reference point (see
  [`CalcBLow()`](https://msetool.openmse.com/reference/CalcBLow.md))?
  Substantially more expensive than the other reference points. Default
  `FALSE`.

- CalcCatchAtSize:

  Logical, or `NA`. Calculate historical and projected
  landings/discards-at-size? Computationally expensive for models with
  many fleets and/or fine seasonal time steps. `NA` (default)
  auto-detects, per stock: skipped unless either a fleet's
  size-composition observation model is configured (relevant when
  `GenerateData = TRUE`) or real size-composition data is supplied for
  conditioning (relevant when `ConditionObs = TRUE`). Set `TRUE` to
  always calculate it regardless or `FALSE` to always skip it.

- CalcCatchAtSizeCpp:

  Logical. Use the C++ implementation of the landings/discards-at-size
  projection instead of its pure-R equivalent? Default `TRUE`. Set
  `FALSE` as a fallback if the C++ version has problems

- DataCV:

  Default coefficient of variation reported in the `CV` slot of
  generated effort, catch, and index data, used where neither real data
  nor the series' `DataCV` (see
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md),
  [`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md),
  [`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md))
  give one. In projection years, series with real historical data report
  their observation-error CV instead (see
  [`DataCV()`](https://msetool.openmse.com/reference/Obs-accessors.md)).
  It sets the reported CV only; observation error is set by the
  observation model. Either a non-negative number for all data types, or
  a list named by data type (`"Effort"`, `"Landings"`, `"Discards"`,
  `"CPUE"`, `"Survey"`), with `0.2` for types not named. Default `0.2`.

- CompRecentYears:

  Positive whole number. Number of most recent calendar years with
  composition data (all their time steps) used to condition the
  composition observation model on real data (see
  [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md)): the
  composition `Shift` and the ratio of `ESS` to `SampleSize` for
  projection years are estimated from these years. Default `10`.

- CompShift:

  Character. How the composition `Shift` varies over years when
  conditioned on real data (see
  [`CompObs()`](https://msetool.openmse.com/reference/CompObs.md)).
  `"AR1"` (default): the yearly deviations of the observed from the
  operating model compositions are summarised by their first principal
  component, whose score follows an AR(1) process into the projection
  years. `"constant"`: one `Shift` per simulation in all years.

- ...:

  Additional named arguments. Any unrecognised names trigger a warning.

## Value

A named list of simulation control settings.

## See also

[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md),
[`CalcRefPoints()`](https://msetool.openmse.com/reference/CalcRefPoints.md),
[`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md),
[`CalcMGT()`](https://msetool.openmse.com/reference/CalcMGT.md),
[`CalcBLow()`](https://msetool.openmse.com/reference/CalcBLow.md)

openMSE Technical Manual: [Running the
Simulation](https://docs.openmse.com/concept-simulate-project.html)

## Examples

``` r
# Default settings
SimControl()
#> $DynamicUnfished
#> [1] TRUE
#> 
#> $RefLandings
#> [1] FALSE
#> 
#> $RefRemovals
#> [1] FALSE
#> 
#> $ConditionObs
#> [1] TRUE
#> 
#> $EstimateBeta
#> [1] FALSE
#> 
#> $GenerateData
#> [1] TRUE
#> 
#> $MSYRefs
#> [1] TRUE
#> 
#> $MSYRefsCpp
#> [1] TRUE
#> 
#> $RefPoints
#> [1] TRUE
#> 
#> $MGT
#> [1] TRUE
#> 
#> $BLow
#> [1] FALSE
#> 
#> $CalcCatchAtSize
#> [1] NA
#> 
#> $CalcCatchAtSizeCpp
#> [1] TRUE
#> 
#> $DataCV
#>   Effort Landings Discards     CPUE   Survey 
#>      0.2      0.2      0.2      0.2      0.2 
#> 
#> $CompRecentYears
#> [1] 10
#> 
#> $CompShift
#> [1] "AR1"
#> 

# Skip MSY reference points
SimControl(MSYRefs = FALSE)
#> $DynamicUnfished
#> [1] TRUE
#> 
#> $RefLandings
#> [1] FALSE
#> 
#> $RefRemovals
#> [1] FALSE
#> 
#> $ConditionObs
#> [1] TRUE
#> 
#> $EstimateBeta
#> [1] FALSE
#> 
#> $GenerateData
#> [1] TRUE
#> 
#> $MSYRefs
#> [1] FALSE
#> 
#> $MSYRefsCpp
#> [1] TRUE
#> 
#> $RefPoints
#> [1] TRUE
#> 
#> $MGT
#> [1] TRUE
#> 
#> $BLow
#> [1] FALSE
#> 
#> $CalcCatchAtSize
#> [1] NA
#> 
#> $CalcCatchAtSizeCpp
#> [1] TRUE
#> 
#> $DataCV
#>   Effort Landings Discards     CPUE   Survey 
#>      0.2      0.2      0.2      0.2      0.2 
#> 
#> $CompRecentYears
#> [1] 10
#> 
#> $CompShift
#> [1] "AR1"
#> 

# Calculate reference yield based on landings
SimControl(RefLandings = TRUE)
#> $DynamicUnfished
#> [1] TRUE
#> 
#> $RefLandings
#> [1] TRUE
#> 
#> $RefRemovals
#> [1] FALSE
#> 
#> $ConditionObs
#> [1] TRUE
#> 
#> $EstimateBeta
#> [1] FALSE
#> 
#> $GenerateData
#> [1] TRUE
#> 
#> $MSYRefs
#> [1] TRUE
#> 
#> $MSYRefsCpp
#> [1] TRUE
#> 
#> $RefPoints
#> [1] TRUE
#> 
#> $MGT
#> [1] TRUE
#> 
#> $BLow
#> [1] FALSE
#> 
#> $CalcCatchAtSize
#> [1] NA
#> 
#> $CalcCatchAtSizeCpp
#> [1] TRUE
#> 
#> $DataCV
#>   Effort Landings Discards     CPUE   Survey 
#>      0.2      0.2      0.2      0.2      0.2 
#> 
#> $CompRecentYears
#> [1] 10
#> 
#> $CompShift
#> [1] "AR1"
#> 

# Also calculate the (expensive) BLow rebuilding reference point
SimControl(BLow = TRUE)
#> $DynamicUnfished
#> [1] TRUE
#> 
#> $RefLandings
#> [1] FALSE
#> 
#> $RefRemovals
#> [1] FALSE
#> 
#> $ConditionObs
#> [1] TRUE
#> 
#> $EstimateBeta
#> [1] FALSE
#> 
#> $GenerateData
#> [1] TRUE
#> 
#> $MSYRefs
#> [1] TRUE
#> 
#> $MSYRefsCpp
#> [1] TRUE
#> 
#> $RefPoints
#> [1] TRUE
#> 
#> $MGT
#> [1] TRUE
#> 
#> $BLow
#> [1] TRUE
#> 
#> $CalcCatchAtSize
#> [1] NA
#> 
#> $CalcCatchAtSizeCpp
#> [1] TRUE
#> 
#> $DataCV
#>   Effort Landings Discards     CPUE   Survey 
#>      0.2      0.2      0.2      0.2      0.2 
#> 
#> $CompRecentYears
#> [1] 10
#> 
#> $CompShift
#> [1] "AR1"
#> 

# Reported CV of generated data by data type
SimControl(DataCV = list(Landings = 0.05, Survey = 0.3))
#> $DynamicUnfished
#> [1] TRUE
#> 
#> $RefLandings
#> [1] FALSE
#> 
#> $RefRemovals
#> [1] FALSE
#> 
#> $ConditionObs
#> [1] TRUE
#> 
#> $EstimateBeta
#> [1] FALSE
#> 
#> $GenerateData
#> [1] TRUE
#> 
#> $MSYRefs
#> [1] TRUE
#> 
#> $MSYRefsCpp
#> [1] TRUE
#> 
#> $RefPoints
#> [1] TRUE
#> 
#> $MGT
#> [1] TRUE
#> 
#> $BLow
#> [1] FALSE
#> 
#> $CalcCatchAtSize
#> [1] NA
#> 
#> $CalcCatchAtSizeCpp
#> [1] TRUE
#> 
#> $DataCV
#>   Effort Landings Discards     CPUE   Survey 
#>     0.20     0.05     0.20     0.20     0.30 
#> 
#> $CompRecentYears
#> [1] 10
#> 
#> $CompShift
#> [1] "AR1"
#> 


```
