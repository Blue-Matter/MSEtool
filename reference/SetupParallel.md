# Set Up Parallel Processing for openMSE Workflows

Configure the global parallel processing strategy used throughout the
openMSE framework via the `future` backend.

## Usage

``` r
SetupParallel(
  workers = parallelly::availableCores(),
  backend = c("auto", "multisession", "multicore", "sequential"),
  max_workers = c("physical", "logical"),
  silent = FALSE
)

DisableParallel(silent = FALSE)

CheckParallel(parallel)
```

## Arguments

- workers:

  Integer. Number of parallel workers. Defaults to
  [`parallelly::availableCores()`](https://parallelly.futureverse.org/reference/availableCores.html).

- backend:

  Character. Parallel backend to use. One of `"auto"` (default),
  `"multisession"`, `"multicore"`, or `"sequential"`. `"auto"` selects a
  safe backend based on the operating system.

- max_workers:

  Character. Which CPU cores to count when determining the worker
  ceiling. `"physical"` (default) limits to physical cores; `"logical"`
  allows hyperthreads. Using `"physical"` is generally recommended.

- silent:

  Logical. If `FALSE` (default), prints a message describing the active
  parallel plan.

- parallel:

  Logical. Has `parallel` been requested?

## Value

All three functions invisibly return a logical scalar:

- `SetupParallel()` and `DisableParallel()` return `TRUE`

- `CheckParallel()` returns `FALSE` if `parallel = FALSE`, `TRUE` if
  `parallel = TRUE` and a parallel plan is active, and throws an error
  if `parallel = TRUE` but no parallel plan is active

## Details

These functions are intended to be called at the beginning (and
optionally the end) of a workflow:

- `SetupParallel()` establishes a parallel execution plan

- `DisableParallel()` restores sequential execution

- `CheckParallel()` validates that a parallel plan is active

`SetupParallel()` spawns background worker processes that persist until
they are explicitly shut down. Always call `DisableParallel()` once your
workflow is finished. If a session ends abnormally (crash, forced kill)
before that happens, its workers are orphaned and keep running; use
[`ListParallelWorkers()`](https://msetool.openmse.com/reference/ListParallelWorkers.md)
to check for these and
[`CleanupOrphanWorkers()`](https://msetool.openmse.com/reference/ListParallelWorkers.md)
to terminate them.

By default, `SetupParallel()` selects a safe, platform-appropriate
backend:

- **Windows**: `multisession`

- **macOS / Linux**: `multisession` (default), with optional `multicore`
  support

Although
[`future::multicore`](https://future.futureverse.org/reference/multicore.html)
is often faster on Unix-like systems, `multisession` is used by default
because it is more robust.

### Global side effects

`SetupParallel()` modifies the global future plan for the current R
session. All packages relying on `future` (including `furrr`) will
inherit this plan until it is changed or reset with `DisableParallel()`.

### Backend options

- `"multisession"` — background R sessions; safe and portable on all
  platforms

- `"multicore"` — forked processes (macOS / Linux only); faster for
  large workloads but may be unsafe with certain compiled code or
  external pointers

- `"sequential"` — disables parallel processing entirely

### Recommended usage

    SetupParallel()          # start of workflow
    # ... analysis code ...
    DisableParallel()        # restore sequential execution

## See also

[`future::plan()`](https://future.futureverse.org/reference/plan.html),
[`parallelly::availableCores()`](https://parallelly.futureverse.org/reference/availableCores.html),
[`furrr::future_map()`](https://furrr.futureverse.org/reference/future_map.html),
[`ListParallelWorkers()`](https://msetool.openmse.com/reference/ListParallelWorkers.md),
[`CleanupOrphanWorkers()`](https://msetool.openmse.com/reference/ListParallelWorkers.md)

## Examples

``` r
if (FALSE) { # \dontrun{
SetupParallel()                        # auto-select backend
SetupParallel(workers = 4)             # explicit worker count
SetupParallel(backend = "multicore")   # multicore on Linux/macOS
DisableParallel()                      # restore sequential execution
} # }
```
