# List and Clean Up Parallel Worker Processes

Clean up orphan worker processes

## Usage

``` r
ListParallelWorkers()

CleanupOrphanWorkers(dry_run = TRUE)
```

## Arguments

- dry_run:

  Logical. If `TRUE` (default), `CleanupOrphanWorkers()` reports what
  would be terminated without actually terminating anything.

## Value

`ListParallelWorkers()` returns a `data.frame` with columns `pid`,
`parent_pid` (`NA` if it could not be determined), `parent_alive` (`NA`
if undetermined), and `orphan` (`TRUE` only when `parent_pid` is known
and confirmed dead). `CleanupOrphanWorkers()` invisibly returns the same
data.frame restricted to the orphaned rows that were (or, under
`dry_run = TRUE`, would be) terminated.

## Details

[`future::multisession`](https://future.futureverse.org/reference/multisession.html)
(the backend
[`SetupParallel()`](https://msetool.openmse.com/reference/SetupParallel.md)
uses) spawns separate, persistent R processes for its workers. If the R
session that created them exits abnormally rather than calling
[`DisableParallel()`](https://msetool.openmse.com/reference/SetupParallel.md)
those worker processes are not automatically cleaned up; each keeps
running (holding whatever memory it had at the time) until manually
killed or the machine restarts.

- `ListParallelWorkers()` finds every such worker process on this
  machine and reports whether its parent R session is still alive.

- `CleanupOrphanWorkers()` terminates only the ones whose parent is
  confirmed gone.

## See also

[`SetupParallel()`](https://msetool.openmse.com/reference/SetupParallel.md),
[`DisableParallel()`](https://msetool.openmse.com/reference/SetupParallel.md),
[`CheckParallel()`](https://msetool.openmse.com/reference/SetupParallel.md)
