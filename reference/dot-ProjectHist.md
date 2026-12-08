# Project a Hist Object Across Management Procedures

Runs the projection loop for one or more management procedures (MPs),
returning a completed
[mse](https://msetool.openmse.com/reference/mse-class.md) object with
projection results for all MPs.

## Usage

``` r
.ProjectHist(
  Hist,
  MPs = NULL,
  parallel = FALSE,
  silent = FALSE,
  nSim = NULL,
  Reduce = TRUE
)
```

## Arguments

- Hist:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) object
  containing the conditioned operating model and historical dynamics, as
  returned by
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md).

- MPs:

  Character vector of MP names, or a named list of MP functions
  (optionally mixed with MP names). See
  [`.ResolveMPs()`](https://msetool.openmse.com/reference/dot-ResolveMPs.md).

- parallel:

  Logical. If `TRUE`, projects each MP in parallel using a `future` plan
  established by
  [`SetupParallel()`](https://msetool.openmse.com/reference/SetupParallel.md).
  Errors if `TRUE` and no parallel plan is active. Default `FALSE`.

- silent:

  Logical. Suppress progress messages if `TRUE`. Default `FALSE`.

- nSim:

  Integer. If provided, reduces the number of simulations to `nSim`
  before projecting. If `NULL` (default), all simulations in `Hist` are
  used.

- Reduce:

  Logical. Reduce object size after simulation for memory efficiency?
  Default `TRUE`. See
  [`ReduceDims()`](https://msetool.openmse.com/reference/ReduceDims.md).

## Value

A [mse](https://msetool.openmse.com/reference/mse-class.md) object
containing projection results for all MPs in `MPs`.
