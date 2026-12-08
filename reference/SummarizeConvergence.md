# Summarize Effort/TAC Solver Convergence

Reports how often the effort/TAC solver failed to converge within
tolerance during a
[`Project()`](https://msetool.openmse.com/reference/Project.md)/[`runMSE()`](https://msetool.openmse.com/reference/runMSE.md)
run, and — where recorded — the per-fleet or per-complex TAC vs.
achieved-catch shortfall behind each failure. A TAC that cannot be
caught at the fleets' effort ceiling or because the fishing mortality
cap (`OM@maxF`) bound, and a multi-complex TAC not caught because
another complex's TAC was reached first, are not solver failures and are
not reported here; see
[`TACAttainment()`](https://msetool.openmse.com/reference/TACAttainment.md)
for every TAC shortfall and its cause.

## Usage

``` r
SummarizeConvergence(MSE, silent = FALSE)
```

## Arguments

- MSE:

  An [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- silent:

  Logical. Suppress the console summary? Default `FALSE`.

## Value

Invisibly, a `data.frame` with one row per fleet or complex involved in
a logged failure: `Sim`, `Year`, `MP`, `Level` (`"Fleet"` or
`"Complex"`), `Name`, `TAC`, `Catch`, `PctAchieved`
(`100 * Catch / TAC`). Zero rows if nothing was logged.
`Level`/`Name`/`TAC`/`Catch`/ `PctAchieved` are `NA` for log entries
recorded before this per- fleet/complex detail was captured.

## Details

The `TAC` values reported are the *effective* TAC the solver actually
targeted, i.e. after any implementation error (`OM@Imp`) has already
been applied — the same target realised landings/removals should be
compared against.

## See also

[`Project()`](https://msetool.openmse.com/reference/Project.md),
[`runMSE()`](https://msetool.openmse.com/reference/runMSE.md),
[`MPFailureRate()`](https://msetool.openmse.com/reference/MPFailureRate.md),
[`TACAttainment()`](https://msetool.openmse.com/reference/TACAttainment.md),
[`EffortAttainment()`](https://msetool.openmse.com/reference/EffortAttainment.md)
