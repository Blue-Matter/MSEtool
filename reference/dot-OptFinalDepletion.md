# Optimize Catchability to Match Final Depletion

Internal function to adjust fleet-specific catchability (q) to match the
target final depletion for each stock in the historical operating model.

## Usage

``` r
.OptFinalDepletion(Hist, parallel = FALSE, silent = FALSE)
```

## Arguments

- Hist:

  A `Hist` object.

- parallel:

  Logical; if `TRUE`, optimizes catchability across simulations in
  parallel using a `future` plan established by
  [`SetupParallel()`](https://msetool.openmse.com/reference/SetupParallel.md).
  Default `FALSE`.

- silent:

  Logical; if `TRUE`, suppress progress output.

  Stocks are grouped by `SRR@SPFrom` connectivity: within each group,
  self-recruiting ("source") stocks each get an independently-fit
  catchability scale, while `SPFrom`-dependent stocks' scale is derived
  as the weighted average of their source(s)' fitted scale. The
  depletion objective is evaluated once per group, against a target
  taken from the group's source stock(s) only; a dependent's own
  `Depletion@Final`/ `Reference` (if set) has no effect.

  The function loops over all simulations (`nSim`) in `Hist` and
  performs numeric optimization to scale the initial catchability to
  achieve the desired final depletion specified in
  `Stock@Depletion@Final`.

  Uses [`stats::optimize`](https://rdrr.io/r/stats/optimize.html) with a
  fallback to `nlminb` if results are near bounds.

## Value

A modified [`Hist()`](https://msetool.openmse.com/reference/Hist.md)
object with optimized `Catchability@Efficiency` in each fleet of the
operating model.
