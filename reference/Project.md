# Project an Operating Model Over the Projection Period

Runs the MSE projection loop for one or more management procedures (MPs)
and returns the projection results: an
[mse](https://msetool.openmse.com/reference/mse-class.md) object for a
[hist](https://msetool.openmse.com/reference/hist-class.md) object, or
an
[MSE-legacy](https://msetool.openmse.com/reference/MSE-legacy-class.md)
object for a
[Hist-legacy](https://msetool.openmse.com/reference/Hist-legacy-class.md)
object.

## Usage

``` r
Project(
  Hist,
  MPs = NULL,
  parallel = FALSE,
  silent = FALSE,
  nSim = NULL,
  Reduce = TRUE,
  extended = FALSE,
  checkMPs = FALSE
)
```

## Arguments

- Hist:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [Hist-legacy](https://msetool.openmse.com/reference/Hist-legacy-class.md)
  object containing the conditioned operating model and historical
  dynamics, as returned by
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md).

- MPs:

  MPs to project: a character vector of names of MP functions available
  in the current environment, or (for
  [hist](https://msetool.openmse.com/reference/hist-class.md) objects) a
  named list of MP functions, optionally mixed with MP names, e.g.
  `list(IR5 = SetMPArgs(IndexRate, CalibYears = 5), 'IndexTarget')`.
  List names are used as the MP names. If `NULL` (default), projects
  `c("CurrentEffort", "CurrentCatch")`. For
  [hist](https://msetool.openmse.com/reference/hist-class.md) objects,
  MPs may also be legacy functions of class `"MP"` (DLMtool/SAMtool),
  which are called on a legacy `Data` object converted from the
  simulated data. Legacy MPs that use life-history data (e.g.
  `Data@Mort`, `Data@vbK`, `Data@L50`) need the `LifeHistory` slot of
  the OM's [obs](https://msetool.openmse.com/reference/obs-class.md)
  objects to be set with
  [`LifeHistoryObs()`](https://msetool.openmse.com/reference/LifeHistoryObs.md);
  otherwise these slots are `NA`. Catch, effort and fleet composition
  data held by area (see
  [data](https://msetool.openmse.com/reference/data-class.md)) are
  passed to an MP summed over areas, unless the MP function has the
  attribute `ByArea` set to `TRUE` (`attr(MyMP, "ByArea") <- TRUE`); the
  MP then receives them with their `Area` dimension.

- parallel:

  Logical or named list controlling parallel execution. For
  [hist](https://msetool.openmse.com/reference/hist-class.md) objects,
  `TRUE` splits the simulations into chunks and projects every MP x
  chunk combination in parallel on the active
  [`SetupParallel()`](https://msetool.openmse.com/reference/SetupParallel.md)
  plan. The number of chunks defaults to the number of workers; set
  `Hist@OM@Control$ProjectChunks` to change it. Results do not depend on
  the number of chunks. A named list is accepted and runs all MPs in
  parallel if any element is `TRUE`. Objects an MP uses (helper
  functions, global variables) are sent to the workers with it when they
  are referenced by name in its code; objects referenced only as
  strings, e.g. `do.call("f", ...)`, are not. For
  [Hist-legacy](https://msetool.openmse.com/reference/Hist-legacy-class.md)
  objects, `TRUE` runs all MPs in parallel, and a named list selects
  individual MPs to run in parallel. Default `FALSE`.

- silent:

  Logical. Suppress progress messages if `TRUE`. Default `FALSE`.

- nSim:

  Integer. If provided, reduces the number of simulations to `nSim`
  before projecting. Only used for
  [hist](https://msetool.openmse.com/reference/hist-class.md) objects.
  If `NULL` (default), all simulations in `Hist` are used.

- Reduce:

  Logical. Reduce object size after simulation for memory efficiency?
  Default `TRUE`. See
  [`ReduceDims()`](https://msetool.openmse.com/reference/ReduceDims.md).
  Only for [hist](https://msetool.openmse.com/reference/hist-class.md)
  objects.

- extended:

  Logical. If `TRUE`, stores full age- and area-structured arrays for
  all years in `MSE@Misc$extended`. Only used for
  [Hist-legacy](https://msetool.openmse.com/reference/Hist-legacy-class.md)
  objects. Substantially increases object size. Default `FALSE`.

- checkMPs:

  Logical. Validate MP names and availability before projecting. Only
  used for
  [Hist-legacy](https://msetool.openmse.com/reference/Hist-legacy-class.md)
  objects. Default `FALSE`.

## Value

An [mse](https://msetool.openmse.com/reference/mse-class.md) object for
a [hist](https://msetool.openmse.com/reference/hist-class.md) object, or
an
[MSE-legacy](https://msetool.openmse.com/reference/MSE-legacy-class.md)
object for a
[Hist-legacy](https://msetool.openmse.com/reference/Hist-legacy-class.md)
object, containing the projection results for all MPs.

## Details

For [hist](https://msetool.openmse.com/reference/hist-class.md) objects,
`Hist@OM@Control` settings used in projections (e.g. `ProjectChunks`,
`EffortOptim`, `DataOM`) are described in
[OMControl](https://msetool.openmse.com/reference/OMControl.md).

For [hist](https://msetool.openmse.com/reference/hist-class.md) objects,
all projected values of an MP that fails for every simulation are `NA`,
as are all projected values of the simulations an MP fails for. The
errors are recorded in the `Log` slot of the returned object. They are
not written to disk unless requested with the `MSEtool.WriteLog` option:

- `options(MSEtool.WriteLog = "path/to/folder")` writes them to a file
  `<MP>_<time>.log` in that folder, creating it if needed.

- `options(MSEtool.WriteLog = TRUE)` writes them to a `Log` folder in
  the working directory.

- `options(MSEtool.WriteLog = FALSE)` (the default) writes nothing.

## See also

[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md),
[`runMSE()`](https://msetool.openmse.com/reference/runMSE.md),
[OMControl](https://msetool.openmse.com/reference/OMControl.md)

openMSE Technical Manual: [Running the
Simulation](https://docs.openmse.com/concept-simulate-project.html),
[Projection
Period](https://docs.openmse.com/tech-historical.html#sec-tech-historical-projection),
[Implementing Management Advice
(technical)](https://docs.openmse.com/tech-advice-implementation.html)
