# Add an Abundance Index to an Operating Model

Adds an observed CPUE or survey index to an
[om](https://msetool.openmse.com/reference/om-class.md) object, together
with its observation model: the index values are appended to
`OM@Data[[Complex]]@Survey` (or `@CPUE`), and an
[indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
object with the index's `Selectivity` is placed in
`OM@Obs[[Complex]][[Name]]`.

## Usage

``` r
AddIndex(
  OM,
  Value,
  Name = NULL,
  CV = NULL,
  Units = c("Biomass", "Number", "Recruitment"),
  Timing = 0,
  Selectivity = NULL,
  Type = c("Survey", "CPUE"),
  Complex = 1,
  IndexObs = IndicesObs()
)

AddAgeIndices(
  OM,
  Value,
  Name = "Survey",
  CV = NULL,
  Units = c("Number", "Biomass"),
  Timing = 0,
  Type = c("Survey", "CPUE"),
  Complex = 1,
  IndexObs = IndicesObs()
)
```

## Arguments

- OM:

  An [om](https://msetool.openmse.com/reference/om-class.md) object.

- Value:

  For `AddIndex()`, a numeric vector of index values named by year, or a
  one-column matrix with years as row names. For `AddAgeIndices()`, a
  numeric matrix with years as rows and age classes as columns. Years
  must be in `Years(OM, "Historical")`; missing years are `NA`.

- Name:

  `character(1)`. Name of the index. For `AddIndex()`, defaults to the
  column name of a one-column matrix `Value`. A CPUE index named after a
  fleet in `OM@Fleet` uses that fleet's selectivity unless `Selectivity`
  is given.

- CV:

  `NULL`, a scalar, or values matching `Value`. Coefficient of variation
  of each observation. Default `NULL`.

- Units:

  `character(1)`. How the population is converted to the index:
  `"Biomass"`, `"Number"`, or `"Recruitment"` (`AddIndex()`, default
  `"Biomass"`); `"Number"` or `"Biomass"` (`AddAgeIndices()`, default
  `"Number"`). See
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).

- Timing:

  `numeric(1)`. Timing of the observations as a fraction of the time
  step (0-1). Default `0`.

- Selectivity:

  Selectivity-at-age of the index: `"Biomass"`, `"SBiomass"`, a numeric
  vector named by age, an array, or a list of these by stock. See
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md)
  for details. Required unless the index is named after a fleet.

- Type:

  `character(1)`. `"Survey"` (default) for fishery-independent indices,
  or `"CPUE"` for fishery-dependent indices.

- Complex:

  Integer. Index of the stock complex (`OM@Data` element) the index
  belongs to. Default `1`.

- IndexObs:

  An
  [indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
  object with other observation model settings for the index, e.g. `CV`,
  `Beta`, or `Areas`. Default
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).
  For `AddIndex()`, give `Selectivity` either here or as the
  `Selectivity` argument, not both. For `AddAgeIndices()`, used as the
  template for every age, and `Selectivity` must not be set.

## Value

`OM` with the index (or indices) added to `OM@Data` and `OM@Obs`.

## Details

`AddAgeIndices()` adds an index observed by age class (e.g., survey
numbers-at-age) as one index per age class, named `"<Name> Age <age>"`,
each with a selectivity of 1 for that age and 0 for all others. Each
age-specific index is conditioned separately, so each has its own
`Efficiency`, `Beta`, residual `CV`, and autocorrelation.

## See also

[`IndicesData()`](https://msetool.openmse.com/reference/IndicesData.md),
[`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md)

## Examples

``` r
OM <- SingleStockOM
Years <- Years(OM, "Historical")

# spawning biomass survey
Index <- setNames(runif(length(Years)), Years)
OM <- AddIndex(OM, Index, Name = "Acoustic", Selectivity = "SBiomass", CV = 0.2)

# survey of ages 3-5
OM <- AddIndex(OM, Index, Name = "Trawl", Units = "Number",
               Selectivity = c("3" = 1, "4" = 1, "5" = 1))

# survey numbers-at-age, one index per age
Ages <- 2:5
Value <- matrix(runif(length(Years) * length(Ages)), length(Years), length(Ages),
                dimnames = list(Year = Years, Age = Ages))
OM <- AddAgeIndices(OM, Value, Name = "Longline Survey", CV = 0.3)

OM@Data[[1]]@Survey@Name
#> [1] "Acoustic"              "Trawl"                 "Longline Survey Age 2"
#> [4] "Longline Survey Age 3" "Longline Survey Age 4" "Longline Survey Age 5"
```
