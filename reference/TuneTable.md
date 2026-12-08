# Tables from a Tuned MP

Returns one of the tables stored in a
[tunemp](https://msetool.openmse.com/reference/tunemp-class.md) object:
the performance of the tuned MP, the ranking of candidate
configurations, the record of every evaluated candidate, the performance
of the tuned MP on the validation operating models, or the simulations
excluded because the MP failed in them.

## Usage

``` r
TuneTable(
  x,
  What = c("Constraints", "Configs", "History", "Validation", "Excluded")
)
```

## Arguments

- x:

  A [tunemp](https://msetool.openmse.com/reference/tunemp-class.md)
  object.

- What:

  Character. `'Constraints'` (default; the tuned MP's metric values),
  `'Configs'` (the ranking of configurations), `'History'` (every
  evaluated candidate), `'Validation'` (the tuned MP's metric values for
  `ValidationHist`), or `'Excluded'` (the simulations excluded because
  the MP failed). See Details.

## Value

A `data.frame`; see Details for the columns.

## Details

Metric values are combined across stocks and `Hist` objects as specified
in
[`TuneObjective()`](https://msetool.openmse.com/reference/TuneObjective.md)
and
[`TuneConstraint()`](https://msetool.openmse.com/reference/TuneObjective.md).
With `'worst'`, the reported value is that of the stock or `Hist` with
the smallest slack. The slack of a constraint is `(Value - Min) / |Min|`
and/or `(Max - Value) / |Max|` (the smaller of the two); a negative
slack means the constraint is not met.

### `'Constraints'`

One row per metric (the objective first, then each constraint), for the
tuned MP. Also printed by
[`show()`](https://msetool.openmse.com/reference/show-MSEtool.md).

- `Name`: name of the metric (`Name` in
  [`TuneObjective()`](https://msetool.openmse.com/reference/TuneObjective.md)
  or
  [`TuneConstraint()`](https://msetool.openmse.com/reference/TuneObjective.md)).

- `Type`: `'objective'` or `'constraint'`.

- `Value`: value of the metric.

- `Min`, `Max`: thresholds of the constraint (`NA` when not set).

- `Slack`: slack of the constraint (`NA` for the objective).

- `Binding`: `TRUE` for constraints with an absolute slack no greater
  than `max(TolPM, 0.01)` (see
  [`TuneControl()`](https://msetool.openmse.com/reference/TuneControl.md)),
  i.e. the constraints that limit the tuned value.

### `'Configs'`

One row per configuration in `Configs` (an empty data frame without
`Configs`, or with a single configuration). `Value` to `Slack` are from
the first stage, the `Tuned` columns from the second stage.

- `Config`: index of the configuration. Matches `Config` in `'History'`.

- `Label`: the configuration's argument values, e.g.
  `'Smooth = TRUE, RecentYears = 2'`.

- `Value`: approximately tuned value of the tuning argument. When the
  constraint boundary lies between two grid values, `Value` is
  interpolated between them.

- `Objective`: objective at `Value` (interpolated in the same way; `NA`
  when infeasible).

- `Feasible`: did any grid value meet every constraint?

- `Status`: `'boundary'`, `'interior'`, `'at_bound'`, or `'infeasible'`
  (see the `Status` slot of
  [tunemp](https://msetool.openmse.com/reference/tunemp-class.md)).

- `Slack`: largest slack across the grid values (`Inf` without
  constraints).

- `TunedValue`, `TunedObjective`, `TunedStatus`: the tuned value,
  objective, and status of the `nRefine` best configurations that were
  tuned fully (`NA` for the others).

### `'History'`

One row per evaluated combination of configuration and tuning-argument
value, in the order they were evaluated.

- `Config`: index of the configuration (`1` without `Configs`).

- `x`: value of the tuning argument.

- `Objective`: value of the objective (`NA` without an objective, or
  when it could not be calculated).

- `Slack`: smallest slack across the constraints (`Inf` without
  constraints, `-Inf` when a metric could not be calculated).

- `Feasible`: does the candidate meet every constraint (within `TolPM`)?

- `FailRate`: largest fraction, across the `Hist` objects, of
  simulations in which the candidate MP returned an error in any year.

- `nExcluded`: number of simulations, summed across the `Hist` objects,
  excluded from the metrics because the MP failed in them for this or
  another candidate of the same stage (see `'Excluded'`).

- One column per metric, named by the metric, with its value.

- `Stage`: `'Configure'` (first stage, on the first `nSimConfig`
  simulations when set) or `'Tune'` (second stage, all simulations).

### `'Validation'`

One row per validation `Hist` object and metric (an empty data frame
without `ValidationHist` in
[`TuneMP()`](https://msetool.openmse.com/reference/TuneMP.md)). Metrics
are calculated for each `Hist` separately and combined across stocks
only.

- `Hist`: name of the validation `Hist` object (`'Validation1'`, ...
  when unnamed).

- `Name`, `Type`, `Value`, `Min`, `Max`: as for `'Constraints'`.

- `Met`: is the constraint met (without tolerance)? `NA` for the
  objective.

- `nFailed`, `nSim`: number of simulations in which the tuned MP failed,
  and the number of simulations. Metrics are calculated on the
  simulations in which it did not fail.

### `'Excluded'`

One row per stage and `Hist` object. The metrics of every candidate in a
stage are calculated on the same simulations: those in which the MP did
not fail for any candidate evaluated in that stage.

- `Stage`: `'Configure'` or `'Tune'`, as for `'History'`.

- `Hist`: name of the `Hist` object.

- `nSim`: number of simulations used in the stage.

- `nExcluded`: number of simulations excluded.

- `Sims`: the excluded simulations (empty when none).

## See also

[`TuneMP()`](https://msetool.openmse.com/reference/TuneMP.md),
[tunemp](https://msetool.openmse.com/reference/tunemp-class.md)

## Examples

``` r
if (FALSE) { # \dontrun{
Hist <- Simulate(SingleStockOM)
Tuned <- TuneMP(Hist, IndexTarget,
                Constraints = TuneConstraint(PM_SBSBMSY, Min = 0.6),
                Configs     = list(RecentYears = 1:3))
TuneTable(Tuned)

# configurations, best first
Cfg <- TuneTable(Tuned, 'Configs')
Cfg[order(-Cfg$Objective), ]

# objective against the tuning argument for the chosen configuration
Evals <- TuneTable(Tuned, 'History')
Evals <- Evals[Evals$Stage == 'Tune', ]
plot(Objective ~ x, data = Evals, log = 'x', col = ifelse(Evals$Feasible, 1, 2))
} # }
```
