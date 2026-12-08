# Per-MP Effort/TAC Solver Failure Rate

Summarizes
[`SummarizeConvergence()`](https://msetool.openmse.com/reference/SummarizeConvergence.md)
into a failure rate per MP, to help decide whether an MP's results are
trustworthy enough to keep in the analysis, or whether it failed to
converge too often and should be excluded.

## Usage

``` r
MPFailureRate(MSE)
```

## Arguments

- MSE:

  An [mse](https://msetool.openmse.com/reference/mse-class.md) object.

## Value

A `data.frame` with one row per MP that has projection results: `MP`,
`N_Failed` (number of distinct sim/year combinations with at least one
logged convergence failure), `N_Total`
(`nSim(MSE) * length(Years(MSE, 'Projection'))`), `FailureRate`
(`N_Failed / N_Total`). Sorted descending by `FailureRate`.

## See also

[`SummarizeConvergence()`](https://msetool.openmse.com/reference/SummarizeConvergence.md)
