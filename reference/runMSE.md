# Run a Management Strategy Evaluation

The primary user-facing function for running a complete MSE. Simulates
historical dynamics with
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md), then
projects forward under one or more management procedures (MPs) with
[`Project()`](https://msetool.openmse.com/reference/Project.md),
returning the projection results.

## Usage

``` r
runMSE(
  OM = NULL,
  MPs = NULL,
  Hist = FALSE,
  silent = FALSE,
  parallel = FALSE,
  extended = FALSE,
  checkMPs = FALSE,
  nSim = NULL,
  nsim = NULL,
  Reduce = TRUE
)
```

## Arguments

- OM:

  An [om](https://msetool.openmse.com/reference/om-class.md),
  [OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [Hist-legacy](https://msetool.openmse.com/reference/Hist-legacy-class.md)
  object. If `NULL` (default), uses
  [SingleStockOM](https://msetool.openmse.com/reference/SingleStockOM.md).

- MPs:

  MPs to project: a character vector of names of MP functions available
  in the current environment, or (for
  [hist](https://msetool.openmse.com/reference/hist-class.md) objects) a
  named list of MP functions, optionally mixed with MP names, e.g.
  `list(IR5 = SetMPArgs(IndexRate, CalibYears = 5), 'IndexTarget')`.
  List names are used as the MP names. If `NULL` (default), projects
  `c("CurrentEffort", "CurrentCatch")`.

- Hist:

  Logical. If `TRUE`, returns the
  [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [Hist-legacy](https://msetool.openmse.com/reference/Hist-legacy-class.md)
  object from
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)
  without running forward projections. Useful for inspecting historical
  dynamics or saving the conditioned OM for later use with
  [`Project()`](https://msetool.openmse.com/reference/Project.md).
  Default `FALSE`.

- silent:

  Logical. Suppress progress messages if `TRUE`. Default `FALSE`.

- parallel:

  Logical, named list, or `"sac"`, controlling parallel execution.
  Passed to
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) and
  [`Project()`](https://msetool.openmse.com/reference/Project.md); see
  those functions for details. Parallel execution for
  [om](https://msetool.openmse.com/reference/om-class.md) and
  [hist](https://msetool.openmse.com/reference/hist-class.md) objects
  requires a plan established by
  [`SetupParallel()`](https://msetool.openmse.com/reference/SetupParallel.md).
  A named list is only accepted for
  [hist](https://msetool.openmse.com/reference/hist-class.md),
  [OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md),
  and
  [Hist-legacy](https://msetool.openmse.com/reference/Hist-legacy-class.md)
  objects. For
  [OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md)
  objects, `"sac"` splits the simulations into chunks and runs
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) and
  [`Project()`](https://msetool.openmse.com/reference/Project.md) for
  each chunk in parallel. Default `FALSE`.

- extended:

  Logical. If `TRUE`, stores full age- and area-structured arrays for
  all years in `MSE@Misc$extended`. Substantially increases object size.
  Only used for
  [OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md)
  and
  [Hist-legacy](https://msetool.openmse.com/reference/Hist-legacy-class.md)
  objects. Default `FALSE`.

- checkMPs:

  Logical. Validate MP names and availability before projecting. Only
  used for
  [OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md)
  and
  [Hist-legacy](https://msetool.openmse.com/reference/Hist-legacy-class.md)
  objects. Default `FALSE`.

- nSim:

  Integer. Reduce the number of simulations to `nSim`. Passed to
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) and
  [`Project()`](https://msetool.openmse.com/reference/Project.md). Used
  for [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), and
  [OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md)
  objects (for the latter only if `nsim` is `NULL`). If `NULL`
  (default), all simulations are used.

- nsim:

  Integer. Reduce the number of simulations of an
  [OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md)
  object to `nsim` if it is less than `OM@nsim`. Only used for
  [OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md)
  objects. Default `NULL`.

- Reduce:

  Logical. Reduce object size after simulation for memory efficiency?
  Passed to
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) and
  [`Project()`](https://msetool.openmse.com/reference/Project.md). See
  [`ReduceDims()`](https://msetool.openmse.com/reference/ReduceDims.md).
  Only used for [om](https://msetool.openmse.com/reference/om-class.md)
  and [hist](https://msetool.openmse.com/reference/hist-class.md)
  objects. Default `TRUE`.

## Value

- If `Hist = TRUE`: a
  [hist](https://msetool.openmse.com/reference/hist-class.md) object for
  an [om](https://msetool.openmse.com/reference/om-class.md) or
  [hist](https://msetool.openmse.com/reference/hist-class.md) input, or
  a
  [Hist-legacy](https://msetool.openmse.com/reference/Hist-legacy-class.md)
  object for an
  [OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md)
  or
  [Hist-legacy](https://msetool.openmse.com/reference/Hist-legacy-class.md)
  input.

- Otherwise: an
  [mse](https://msetool.openmse.com/reference/mse-class.md) object for
  an [om](https://msetool.openmse.com/reference/om-class.md) or
  [hist](https://msetool.openmse.com/reference/hist-class.md) input, or
  an
  [MSE-legacy](https://msetool.openmse.com/reference/MSE-legacy-class.md)
  object for an
  [OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md)
  or
  [Hist-legacy](https://msetool.openmse.com/reference/Hist-legacy-class.md)
  input.

If an error occurs during
[`Project()`](https://msetool.openmse.com/reference/Project.md), the
historical simulations are returned with a warning.

## Details

Accepts either an operating model
([om](https://msetool.openmse.com/reference/om-class.md) or
[OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md))
or a pre-conditioned historical object
([hist](https://msetool.openmse.com/reference/hist-class.md) or
[Hist-legacy](https://msetool.openmse.com/reference/Hist-legacy-class.md)).

When a historical object is provided,
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) is
skipped and the existing historical dynamics are used directly, saving
computation time when projecting new MPs.

If `OM = NULL`, uses
[SingleStockOM](https://msetool.openmse.com/reference/SingleStockOM.md)
and projects example MPs
[CurrentEffort](https://msetool.openmse.com/reference/ExampleMPs.md) and
[CurrentCatch](https://msetool.openmse.com/reference/ExampleMPs.md) as a
quick demonstration.

`runMSE()` runs
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) with
the default
[`SimControl()`](https://msetool.openmse.com/reference/SimControl.md)
settings. To control which optional calculations are performed (e.g.,
MSY or landings-based reference points, observation model conditioning,
data generation), call
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) with
`control = SimControl(...)` and pass the result to
[`Project()`](https://msetool.openmse.com/reference/Project.md).

## See also

[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md),
[`Project()`](https://msetool.openmse.com/reference/Project.md),
[OMControl](https://msetool.openmse.com/reference/OMControl.md)

openMSE Technical Manual: [Running the
Simulation](https://docs.openmse.com/concept-simulate-project.html)
