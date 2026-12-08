# Check MSE Run Status and Log Failures

Checks whether an MP run succeeded or failed, reports results to the
console, and writes a log file for any simulation-level failures.

## Usage

``` r
.CheckMSERun(
  Proj,
  MSE,
  MPName,
  StartTime,
  EndTime,
  Error,
  ErrorMessage,
  silent = FALSE,
  mp = 1,
  nMP = 1
)
```

## Arguments

- Proj:

  A `Hist` object .

- MSE:

  An MSE object (currently unused, reserved for future use).

- MPName:

  Character. Name of the management procedure.

- StartTime:

  A `POSIXct` timestamp from before the MP was run.

- EndTime:

  A `POSIXct` timestamp from after the MP was run.

- Error:

  Logical. `TRUE` if the MP threw an error.

- ErrorMessage:

  Character or condition. The error message if `Error` is `TRUE`.

- silent:

  Logical. Suppress the success message? Failures are always reported.

- mp:

  Integer. Index of the MP.

- nMP:

  Integer. Total number of MPs being projected.

## Value

A list with `Proj` (the `Proj` object) and `AllFailed` (logical - `TRUE`
if every simulation logged a failure at some point during the run,
meaning the `MSE` object should not be updated for this MP).
