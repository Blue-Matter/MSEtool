# Update fishing effort for a single simulation

Converts effort advice to absolute values, optionally distributes it
over areas, then writes the minimum prescribed effort across complexes
into `Proj@Effort` for all future time steps. Each fleet's
`Proj@Distribution` for all future time steps is set from the area
matrix of its binding complex, or to `NA` (area split computed by the
engine) when that advice has no area matrix. Status-quo effort (empty
advice, flagged by `.CheckTACEffort()`) is relative effort 1 with the
last historical year's seasonal pattern; fleets with a user-specified
historical distribution keep their last historical distribution. A fleet
whose advice sets neither a TAC nor an effort keeps the last effort its
complex advised for it, with that advice's area split
(`Proj@Misc$EffortRecord`); a TAC clears the record. Skips advice
objects not of class `"advice"`. For multi-stock OMs, also (re)optimises
each fleet's stock-specific targeting weights for the current year at
this fixed effort - see
[`.OptTargetingMultiStock()`](https://msetool.openmse.com/reference/dot-OptTargetingMultiStock.md).

## Usage

``` r
.UpdateEffortSim(
  Proj,
  sim,
  Year,
  YearsHist,
  YearsProj,
  AdviceList,
  LastAdviceList,
  FleetNames,
  StockNames,
  Complexes,
  Areas,
  Season = NULL,
  EverySeason = FALSE,
  SeasonalEffortAllocation = NULL,
  lambda_scale = 1,
  n_recent = 5,
  maxEval = 500
)
```

## Arguments

- Proj:

  A `Proj` object.

- sim:

  Integer. Simulation index.

- Year:

  Integer. Current projection year.

- YearsHist:

  Integer vector of historical years.

- YearsProj:

  Integer vector of projection years.

- AdviceList:

  List of `advice` objects for this simulation, one per complex.

- LastAdviceList:

  Same structure as `AdviceList` for the previous year.

- FleetNames:

  Character vector of fleet names.

- StockNames:

  Character vector of stock names.

- Complexes:

  List mapping complex indices to stock indices.

- Areas:

  Integer vector of area indices.

- SeasonalEffortAllocation:

  Named list (one element per complex) of `nSim` x `Seasons` x `nFleet`
  arrays splitting annual effort advice across seasons. See
  [`.SeasonalEffortAllocation()`](https://msetool.openmse.com/reference/dot-SeasonalEffortAllocation.md).
  Derived if `NULL`.

## Value

Updated `Proj` object.
