# Settings for Tuning an MP

Controls for
[`TuneMP()`](https://msetool.openmse.com/reference/TuneMP.md). See the
Details of [`TuneMP()`](https://msetool.openmse.com/reference/TuneMP.md)
for how they are used.

## Usage

``` r
TuneControl(
  Interval = c(0.1, 10),
  nGrid = 7,
  Expand = TRUE,
  ExpandFactor = 3,
  MaxExpand = 2,
  nPerRound = NULL,
  MaxIter = 10,
  TolTune = 0.01,
  TolPM = 0.005,
  TolObj = 0.001,
  Direction = c("increasing", "decreasing"),
  nGridConfig = 5,
  nSimConfig = NULL,
  nRefine = 1,
  MaxConfigs = 200,
  ValidateConfigs = TRUE,
  MaxFailRate = 0.05,
  KeepMSE = FALSE,
  DryRun = FALSE
)
```

## Arguments

- Interval:

  Numeric vector, length 2. Initial range of the tuning argument.
  Default `c(0.1, 10)`.

- nGrid:

  Positive integer. Number of log-spaced values in the initial grid.
  Default `7`.

- Expand:

  Logical. Extend the range when needed? Default `TRUE`.

- ExpandFactor:

  Number greater than 1. Factor by which the range is extended. Default
  `3`.

- MaxExpand:

  Non-negative integer. Maximum number of extensions. Default `2`.

- nPerRound:

  `NULL` (default: the number of parallel workers when
  `parallel = TRUE`, else `1`) or the number of values evaluated per
  refinement round.

- MaxIter:

  Positive integer. Maximum number of refinement rounds. Default `10`.

- TolTune:

  Positive number. Relative width of the tuning-argument bracket at
  which refinement stops. Default `0.01`.

- TolPM:

  Non-negative number. Constraint slack tolerance. Default `0.005`.

- TolObj:

  Positive number. Relative change in the objective at which refinement
  of an interior optimum stops. Default `0.001`.

- Direction:

  Character. `'increasing'` (default) if larger values of the tuning
  argument give higher catches (as for `tunepar`), otherwise
  `'decreasing'`. Used when `Objective = NULL`.

- nGridConfig:

  Positive integer. Number of values of the tuning argument evaluated
  for each configuration in the first stage. Default `5`.

- nSimConfig:

  `NULL` (default, all) or the number of simulations used in the first
  stage.

- nRefine:

  Positive integer. Number of best configurations tuned fully. Default
  `1`.

- MaxConfigs:

  Positive integer. Maximum number of configurations. Default `200`.

- ValidateConfigs:

  Logical. Apply the MP (with each configuration) to the historical data
  of the first `Hist` before projecting, to catch invalid arguments?
  Default `TRUE`.

- MaxFailRate:

  Number in `[0, 1]`. Largest fraction of the simulations of a `Hist` in
  which the MP may fail (return an error in any year), for a single
  candidate or across the candidates of a stage, before
  [`TuneMP()`](https://msetool.openmse.com/reference/TuneMP.md) stops
  with an error. The simulations in which the MP fails are excluded from
  the metrics of every candidate of the stage. Default `0.05`.

- KeepMSE:

  Logical. Keep the
  [mse](https://msetool.openmse.com/reference/mse-class.md) objects of
  every evaluation (`@MSE` of the result)? Default `FALSE`.

- DryRun:

  Logical. Only report the number of projections and an estimate of the
  run time? Default `FALSE`.

## Value

A list of class `tunecontrol`.

## See also

[`TuneMP()`](https://msetool.openmse.com/reference/TuneMP.md)
