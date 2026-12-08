# The `tunemp` S4 Class

The result of
[`TuneMP()`](https://msetool.openmse.com/reference/TuneMP.md).

## Usage

``` r
# S4 method for class 'tunemp'
show(object)
```

## Arguments

- object:

  A `tunemp` object.

## Slots

- `MP`:

  The tuned management procedure: `MP` with the chosen configuration and
  tuning argument set (see
  [`SetMPArgs()`](https://msetool.openmse.com/reference/SetMPArgs.md)),
  and a `Tuning` attribute summarising the tuning.

- `MPName`:

  Character. Name of the MP that was tuned.

- `Args`:

  Named list of the argument values set in `MP`.

- `Status`:

  Character. How the tuning ended: `'boundary'` (at the constraint
  boundary), `'interior'` (at a peak of the objective within the
  constraints), `'at_bound'` (the objective was still increasing at the
  end of the searched range), or `'infeasible'` (no value met the
  constraints; the value closest to meeting them is returned).

- `Objective`:

  Numeric. Objective value of the tuned MP (`NA` without an objective).

- `Constraints`:

  `data.frame` of each metric's value, thresholds, slack, and whether
  the constraint is binding, for the tuned MP.

- `Configs`:

  `data.frame` ranking the configurations of the first stage (empty
  without `Configs`).

- `History`:

  `data.frame` of every evaluated candidate.

- `Validation`:

  `data.frame` of the tuned MP's metrics for `ValidationHist` (empty
  without it). See
  [`TuneTable()`](https://msetool.openmse.com/reference/TuneTable.md)
  for the columns of these tables.

- `Excluded`:

  `data.frame` of the simulations of each `Hist` excluded from the
  metrics because the MP failed in them. See
  [`TuneTable()`](https://msetool.openmse.com/reference/TuneTable.md).

- `MSE`:

  List of the [mse](https://msetool.openmse.com/reference/mse-class.md)
  objects of every evaluation, with `KeepMSE = TRUE` in
  [`TuneControl()`](https://msetool.openmse.com/reference/TuneControl.md).

- `Settings`:

  List of the metrics,
  [`TuneControl()`](https://msetool.openmse.com/reference/TuneControl.md)
  settings, `HistWeights`, and `TuneArg`.

## See also

[`TuneMP()`](https://msetool.openmse.com/reference/TuneMP.md),
[`TuneTable()`](https://msetool.openmse.com/reference/TuneTable.md)
