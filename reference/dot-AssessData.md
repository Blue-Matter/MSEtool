# Add observed data to an imported operating model

Add observed data to an imported operating model

## Usage

``` r
.AssessData(OM, Data)
```

## Arguments

- OM:

  An [om](https://msetool.openmse.com/reference/om-class.md) object with
  one stock.

- Data:

  A named list with optional elements `Landings` (matrix `[Year, Fleet]`
  of landings in biomass, with dimnames), `LandingsCV` (matrix of CVs
  matching `Landings`), `Survey` (a list with matrices `Value` and `CV`
  `[Year, Index]`, `Obs`, a named list of
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md)
  objects, one per index, and optional `Units` and `Timing`, one per
  index), and `LandingsAtAge` and `SurveyAtAge` (arrays
  `[Year, Fleet, Age]` and `[Year, Index, Age]` of composition counts,
  with dimnames).

## Value

The `OM` with `OM@Data` and `OM@Obs` updated.
