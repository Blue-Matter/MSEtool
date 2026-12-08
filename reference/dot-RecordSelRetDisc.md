# Record Selectivity, Retention, and Discard Mortality Records changes in selectivity, retention, and discard mortality for each fleet and MP relative to the original OM, storing only slots where values differ. Returns `MSE` unchanged for a given slot if all fleet/area comparisons are identical.

Record Selectivity, Retention, and Discard Mortality Records changes in
selectivity, retention, and discard mortality for each fleet and MP
relative to the original OM, storing only slots where values differ.
Returns `MSE` unchanged for a given slot if all fleet/area comparisons
are identical.

## Usage

``` r
.RecordSelRetDisc(MSE, Proj, MPName, YearsProj)
```

## Arguments

- MSE:

  An MSE object.

- Proj:

  A projection object containing updated fleet parameters.

- MPName:

  Character. Name of the management procedure.

- YearsProj:

  Integer vector of projection year indices to subset.

## Value

The `MSE` object with `MSE@Misc[["Selectivity"]]`,
`MSE@Misc[["Retention"]]`, and `MSE@Misc[["DiscardMortality"]]` updated
for “MPName\`.
