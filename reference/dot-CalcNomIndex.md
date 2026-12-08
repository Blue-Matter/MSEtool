# Calculate the nominal (selectivity-weighted) fishery index

Shared core for conditioning
([`.ConditionObsIndex()`](https://msetool.openmse.com/reference/dot-ConditionObsIndex.md)),
historical and projected data generation
([`.GenHistDataIndices()`](https://msetool.openmse.com/reference/dot-GenHistDataIndices.md),
[`.GenProjDataIndex()`](https://msetool.openmse.com/reference/dot-GenProjDataIndex.md)),
and index-fit diagnostics
([`PlotIndexFit()`](https://msetool.openmse.com/reference/PlotIndexFit.md)).

## Usage

``` r
.CalcNomIndex(
  Number_List,
  object,
  stocks,
  fleet,
  IndexObs,
  Years,
  sim = NULL,
  timing = NA_real_,
  TSIndex = NULL,
  apply_timing = TRUE,
  Units = NULL,
  recruitment_years = NULL
)
```

## Arguments

- Number_List:

  Named list of numbers-at-age arrays per stock. Each element is either
  `[Sim x Age x Year x Area]`, `[Age x Year x Area]`, or `[Age x Area]`
  (single year / simulation slice).

- object:

  A `hist`-like object (`Hist`, `Proj`, or `mse`).

- stocks:

  Integer vector of stock indices in the complex.

- fleet:

  Character fleet / index name.

- IndexObs:

  An
  [indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
  object.

- Years:

  Numeric calendar year(s) to include.

- sim:

  Optional simulation replicate index.

- timing:

  Numeric fraction of the time step at which the index is observed, for
  within-step mortality decay. `NA` skips decay.

- TSIndex:

  Optional integer time-step index(es) matching `Years` in the
  population arrays. When `NULL`, matched from array dimnames.

- apply_timing:

  Logical. Apply timing decay? Default `TRUE`.

- Units:

  Index units; defaults to `IndexObs@Units` or `"Biomass"`.

- recruitment_years:

  Optional calendar years for seasonal recruitment indexing (see
  [`.ApplyIndexUnits()`](https://msetool.openmse.com/reference/dot-ApplyIndexUnits.md)).

## Value

Numeric matrix (`nSim x nYear`) when `sim` is `NULL`; numeric vector of
length `nYear` (or scalar when `Years` is length 1) when `sim` is set.

## Details

Computes the selectivity-weighted, area-restricted population index that
`Beta` and `Efficiency` are calibrated against:
`Observed = Efficiency * NomIndex^Beta * Error`.
