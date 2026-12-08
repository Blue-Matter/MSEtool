# Get or Set the Selectivity of an Index

Access or replace the selectivity-at-age of a CPUE or survey index in an
[om](https://msetool.openmse.com/reference/om-class.md) object, stored
in `OM@Obs[[Complex]][[Name]]@Survey` (or `@CPUE`). The replacement form
creates the index's
[obs](https://msetool.openmse.com/reference/obs-class.md) entry when it
does not exist, e.g. for a survey added directly to `OM@Data`.

## Usage

``` r
IndexSelectivity(x, Name, Type = c("Survey", "CPUE"), Complex = 1)

IndexSelectivity(x, Name, Type = c("Survey", "CPUE"), Complex = 1) <- value
```

## Arguments

- x:

  An [om](https://msetool.openmse.com/reference/om-class.md) object.

- Name:

  `character(1)`. Name of the index, as in `OM@Data`.

- Type:

  `character(1)`. `"Survey"` (default) or `"CPUE"`.

- Complex:

  Integer. Index of the stock complex. Default `1`.

- value:

  Selectivity of the index: `"Biomass"`, `"SBiomass"`, a numeric vector
  named by age, an array, a list of these by stock, or `NULL` for the
  selectivity of the fleet with the same name. See
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md).

## Value

`IndexSelectivity()` returns the index's selectivity specification, or
`NULL` when none is set. `IndexSelectivity<-` returns `x` with the
selectivity replaced.

## See also

[`AddIndex()`](https://msetool.openmse.com/reference/AddIndex.md),
[`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md)

## Examples

``` r
OM <- SingleStockOM
Years <- Years(OM, "Historical")
Value <- matrix(runif(length(Years)), ncol = 1, dimnames = list(Year = Years, Index = "Acoustic"))
Data(OM) <- Data(Survey = IndicesData(Name = "Acoustic", Value = Value))
IndexSelectivity(OM, "Acoustic") <- "SBiomass"
IndexSelectivity(OM, "Acoustic")
#> [1] "SBiomass"
```
