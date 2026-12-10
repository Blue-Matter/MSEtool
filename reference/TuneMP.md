# Tune a Management Procedure to Meet Management Objectives

Finds the value of a management procedure's tuning argument (`tunepar`
by default) that maximises an objective performance metric (e.g. mean
landings) while meeting minimum or maximum thresholds on other
performance metrics (e.g. `P(SB > SBMSY) >= 0.6`), evaluated over one or
more [hist](https://msetool.openmse.com/reference/hist-class.md)
objects. Optionally, first chooses the best values of other MP arguments
from a set of candidate configurations.

## Usage

``` r
TuneMP(
  Hist,
  MP,
  Objective = TuneObjective(PM_Landings),
  Constraints = list(),
  Configs = NULL,
  HistWeights = NULL,
  TuneArg = "tunepar",
  Control = TuneControl(),
  ValidationHist = NULL,
  parallel = FALSE,
  silent = FALSE
)
```

## Arguments

- Hist:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) object,
  or a (named) list of them (e.g. a reference set of operating models).

- MP:

  An MP function (or its name) with a `TuneArg` argument.

- Objective:

  A
  [`TuneObjective()`](https://msetool.openmse.com/reference/TuneObjective.md)
  object, or `NULL` to maximise the tuning argument subject to the
  constraints. Default `TuneObjective(PM_Landings)`.

- Constraints:

  A
  [`TuneConstraint()`](https://msetool.openmse.com/reference/TuneObjective.md)
  object or a list of them.

- Configs:

  `NULL` (default), or candidate configurations of other MP arguments;
  see Details.

- HistWeights:

  `NULL` (default, equal weights) or a positive numeric vector, one per
  `Hist`, used by metrics with `HistSummary = 'weighted'`.

- TuneArg:

  Character. Name of the numeric MP argument to tune. Default
  `'tunepar'`.

- Control:

  A
  [`TuneControl()`](https://msetool.openmse.com/reference/TuneControl.md)
  list.

- ValidationHist:

  `NULL` (default), or a
  [hist](https://msetool.openmse.com/reference/hist-class.md) object or
  list of them, used only to report the final MP's performance.

- parallel:

  Logical. Project candidates in parallel (see
  [`SetupParallel()`](https://msetool.openmse.com/reference/SetupParallel.md))?
  Default `FALSE`.

- silent:

  Logical. Suppress progress messages? Default `FALSE`.

## Value

A [tunemp](https://msetool.openmse.com/reference/tunemp-class.md) object
(invisibly). The tuned MP is `@MP`. See Results in Details.

## Details

### Objective and constraints

The objective and constraints are performance metric functions (see
[PM](https://msetool.openmse.com/reference/PM.md),
[`NewPM()`](https://msetool.openmse.com/reference/NewPM.md)), specified
with
[`TuneObjective()`](https://msetool.openmse.com/reference/TuneObjective.md)
and
[`TuneConstraint()`](https://msetool.openmse.com/reference/TuneObjective.md).
When the objective is still increasing at the boundary set by the
constraints (e.g. yield increases with `tunepar` until the biomass
constraint is breached), the result is the feasible value closest to
that boundary. When the objective peaks inside the feasible range, the
result is that peak.

With `Objective = NULL`, the tuning argument itself is maximised (or,
with `Direction = 'decreasing'` in
[`TuneControl()`](https://msetool.openmse.com/reference/TuneControl.md),
minimised) subject to the constraints: the classic tuning of an MP to a
target.

### Search

The tuning argument is first evaluated on a grid of `nGrid` log-spaced
values over `Interval` (see
[`TuneControl()`](https://msetool.openmse.com/reference/TuneControl.md)).
All grid values are projected in one
[`Project()`](https://msetool.openmse.com/reference/Project.md) call per
`Hist` object, so they run in parallel when `parallel = TRUE`. The range
is extended by `ExpandFactor` (up to `MaxExpand` times) when no grid
value meets the constraints, or when the objective is still increasing
at the end of the range. The best grid value is then refined towards the
constraint boundary, evaluating `nPerRound` values per round, until the
bracket is narrower than `TolTune` (relative), the slack is within
`TolPM`, the objective changes by less than `TolObj` (relative), or
after `MaxIter` rounds.

The slack of a constraint is `(Value - Min) / |Min|` and/or
`(Max - Value) / |Max|`. A value is feasible when every slack is at
least `-TolPM`.

Every candidate is evaluated with the same process and observation
errors (stored in each `Hist`), and any random numbers drawn by the MP
are seeded from `OM@Seed` (see
[`Project()`](https://msetool.openmse.com/reference/Project.md)), so
tuned performance is reproduced exactly by
[`Project()`](https://msetool.openmse.com/reference/Project.md).

### MP failures

When an MP returns an error for a simulation in
[`Project()`](https://msetool.openmse.com/reference/Project.md), every
projection value of that simulation is `NA` for that MP. Within each
stage (the comparison of configurations, then the tuning), the metrics
of every candidate are calculated on the same simulations of each
`Hist`: those in which the MP did not fail for any candidate evaluated
in that stage. When a candidate fails in further simulations, they are
removed from the metrics of every candidate of the stage.

`TuneMP()` stops with an error when the MP fails in a larger fraction of
the simulations of a `Hist` than `MaxFailRate` (see
[`TuneControl()`](https://msetool.openmse.com/reference/TuneControl.md)),
for a single candidate or across the candidates of a stage. The error
names the candidate, the `Hist`, the number of failed simulations, and
the most common error messages. The excluded simulations are reported by
[`TuneTable()`](https://msetool.openmse.com/reference/TuneTable.md)
(`'Excluded'`) and when the result is printed.

Failures of the tuned MP for `ValidationHist` do not stop `TuneMP()`:
the validation metrics are calculated on the simulations in which it did
not fail, the number of failed simulations is reported in the
`'Validation'` table, and a warning is given when their fraction exceeds
`MaxFailRate`.

### Configurations (optional first stage)

`Configs` gives candidate values of other MP arguments. It can be a
named list of candidate values (all combinations are evaluated; wrap
vector-valued candidates in
[`list()`](https://rdrr.io/r/base/list.html), e.g.
`IndexWeight = list(c(1, 1), c(2, 1))`), a list of named lists (each a
configuration), or a data frame (one configuration per row; list-columns
allowed). Configurations are compared at their own approximately tuned
value: each is evaluated on a coarse grid of `nGridConfig` values of the
tuning argument (optionally on the first `nSimConfig` simulations), its
constrained optimum is interpolated, and the configurations are ranked
by the objective there. The `nRefine` best are then tuned fully, and the
one with the highest objective is returned. Selecting configurations on
the same operating models used to tune them is optimistic;
`ValidationHist` reports the performance of the final MP on other
operating models.

### The MP

`MP` must be an MP function (class `mp` or `mmp`) with an argument named
`TuneArg` that takes a single positive number; the search is on the log
scale. Arguments in `Configs` must be arguments of `MP` (unless `MP` has
a `...` argument). Candidates are made with
[`SetMPArgs()`](https://msetool.openmse.com/reference/SetMPArgs.md), so
the other arguments of `MP` keep their defaults.

### Results

The tuned MP is `@MP`, ready for
[`Project()`](https://msetool.openmse.com/reference/Project.md). Its
`Tuning` attribute records the tuned value, the other arguments, the
status, and the constraint table. Printing the result shows the tuned
value, the configuration, and the value and slack of each metric.

`@Status` reports how the tuning ended:

- `'boundary'`: the objective is still increasing where a constraint is
  breached, and the tuned value is the feasible value closest to that
  boundary. The binding constraints have `Binding = TRUE` in the
  constraint table.

- `'interior'`: the objective peaks within the feasible range.

- `'at_bound'`: the objective was still increasing at the end of the
  searched range after the permitted extensions. Widen `Interval` or
  increase `MaxExpand` in
  [`TuneControl()`](https://msetool.openmse.com/reference/TuneControl.md).

- `'infeasible'`: no evaluated value met every constraint. The value
  closest to meeting them (largest slack) is returned; the constraints
  may be unattainable for this MP.

[`TuneTable()`](https://msetool.openmse.com/reference/TuneTable.md)
returns the constraint table, the ranking of configurations, every
evaluated candidate, the validation results, and the excluded
simulations. The full
[mse](https://msetool.openmse.com/reference/mse-class.md) objects of
every evaluation are kept with `KeepMSE = TRUE` in
[`TuneControl()`](https://msetool.openmse.com/reference/TuneControl.md).
With `DryRun = TRUE`, `TuneMP()` instead returns (invisibly) a list with
the number of projections in each stage and an estimate of the run time.

## See also

[`TuneObjective()`](https://msetool.openmse.com/reference/TuneObjective.md),
[`TuneConstraint()`](https://msetool.openmse.com/reference/TuneObjective.md),
[`TuneControl()`](https://msetool.openmse.com/reference/TuneControl.md),
[`TuneTable()`](https://msetool.openmse.com/reference/TuneTable.md),
[`SetMPArgs()`](https://msetool.openmse.com/reference/SetMPArgs.md),
[PM](https://msetool.openmse.com/reference/PM.md)

## Examples

``` r
# \donttest{
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [663ms]
#> ✔ Initialized hist object [509ms]
#> ✔ Calculated equilibrium unfished conditions [474ms]
#> ✔ Calculated dynamic unfished conditions [29ms]
#> ✔ Optimized catchability (q) for final depletion [89ms]
#> ✔ Calculated MSY reference points [107ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [564ms]
#> ✔ Generated historical data [45ms]
#> ✔ `Simulate()` completed [2.8s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.

# check the run time first
TuneMP(Hist, IndexTarget, Constraints = TuneConstraint(PM_SBSBMSY, Min = 0.6),
       Control = TuneControl(DryRun = TRUE))
#> Dry run: 1 configuration x 1 Hist object.
#> • Stage 1: 0 MP projections; Stage 2: up to 25.
#> • About 1.9 s per MP projection: up to 0.8 min (less when MPs are projected
#>   together or in parallel).
# }

if (FALSE) { # \dontrun{
Hist <- Simulate(SingleStockOM)

# tune to a target: the largest tunepar with P(SB > SBMSY) >= 0.6
Tuned <- TuneMP(Hist, IndexTarget, Objective = NULL,
                Constraints = TuneConstraint(PM_SBSBMSY, Min = 0.6))

# maximise landings subject to constraints, choosing among configurations
Tuned <- TuneMP(Hist, IndexTarget,
                Objective   = TuneObjective(PM_Landings),
                Constraints = list(TuneConstraint(PM_SBSBMSY, Min = 0.6),
                                   TuneConstraint(PM_Safety, Lim = 0.4, Min = 0.9)),
                Configs     = list(Smooth = c(TRUE, FALSE), RecentYears = 1:2))
Tuned
TuneTable(Tuned, 'Configs')
MSE <- Project(Hist, MPs = list(IT_Tuned = Tuned@MP))

# tune over a reference set, validate on a robustness set
OM_LowM <- SingleStockOM
OM_LowM@Stock[[1]]@NaturalMortality@Pars$M <- c(0.25, 0.3)
OM_HighSteep <- SingleStockOM
OM_HighSteep@Stock[[1]]@SRR@Pars$h <- c(0.9, 0.95)
HistBase      <- Simulate(SingleStockOM)
HistLowM      <- Simulate(OM_LowM)
HistHighSteep <- Simulate(OM_HighSteep)
Tuned <- TuneMP(list(Base = HistBase, LowM = HistLowM), IndexTarget,
                Constraints    = TuneConstraint(PM_SBSBMSY, Min = 0.6, HistSummary = 'worst'),
                ValidationHist = list(HighSteep = HistHighSteep))
TuneTable(Tuned, 'Validation')
} # }
```
