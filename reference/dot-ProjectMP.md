# Project a `Hist` Object for a Single Management Procedure

Runs the projection loop for a single MP over all projection years. In
each year, data are simulated, the MP is applied (if a management year),
advice is stored, population dynamics are updated, and fishery dynamics
are simulated. Returns an updated `MSE` object.

## Usage

``` r
.ProjectMP(
  Proj,
  MSE,
  MPName,
  MPfunction,
  mp = 1,
  YearsHist,
  YearsProj,
  silent = FALSE,
  nMP = 1,
  Store = NULL
)
```

## Arguments

- Proj:

  `Hist` object containing the operating model state.

- MSE:

  `MSE` object to be updated with projection results.

- MPName:

  Character. Name of the management procedure.

- MPfunction:

  Function. The MP to apply; must accept a `Data` object and return an
  `Advice` object.

- mp:

  Integer. Index of the MP within the `MSE` object. Default: `1`.

- YearsHist:

  Integer vector. Historical (conditioning) years.

- YearsProj:

  Integer vector. Projection years to iterate over.

- silent:

  Logical. If `TRUE`, suppresses the progress bar. Default: `FALSE`.

- nMP:

  Integer. Total number of MPs being projected. Default: `1`.

## Value

An updated `MSE` object. If an error occurs during projection, the error
is logged and the partial `MSE` object is returned.
