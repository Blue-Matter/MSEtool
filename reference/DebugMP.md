# Debug a Failed Management Procedure

Returns the inputs of a management procedure (MP) call that failed
during [`Project()`](https://msetool.openmse.com/reference/Project.md):
the `Data` object the MP was given, the simulation, year and
stock/complex, the MP function and its argument values, the error
message and the call stack at the error. With `run = TRUE`, the MP is
called again on the same `Data`, with the same random seed, and steps
into the MP function in the debugger.

## Usage

``` r
DebugMP(MSE, MP = NULL, Sim = NULL, Year = NULL, run = FALSE)
```

## Arguments

- MSE:

  An [mse](https://msetool.openmse.com/reference/mse-class.md) object
  returned by
  [`Project()`](https://msetool.openmse.com/reference/Project.md).

- MP:

  Character. Name of the MP. Default `NULL` uses the first MP with a
  stored failure.

- Sim:

  Integer. Simulation number. Default `NULL` uses the first stored
  failure of `MP`.

- Year:

  Numeric. Projection year (time step). Default `NULL` uses the first
  stored failure of `MP`.

- run:

  Logical. Call the MP again on the stored inputs? In an interactive
  session, the MP function is opened in the debugger with
  [`debugonce()`](https://rdrr.io/r/base/debug.html). Default `FALSE`.

## Value

If `run = FALSE`, an object of class `mpdebug`: a list with elements

- `MP`:

  Name of the MP.

- `Sim`, `Year`, `Stock`:

  Simulation, year and stock/complex of the failed call.

- `Message`:

  The logged error message.

- `Function`:

  The MP function.

- `Args`:

  Named list of the argument values of the MP, other than `Data`.

- `Data`:

  The [data](https://msetool.openmse.com/reference/data-class.md) object
  the MP was given (a named list of them, `DataList`, for an `mmp`-class
  MP).

- `Returned`:

  The value the MP returned when it ran without error but its `Advice`
  was invalid; otherwise `NULL`.

- `Calls`:

  Character vector of the call stack at the error.

- `Seed`:

  The seed of the MP call.

If `run = TRUE`, the value returned by the MP.

## Details

An MP call fails when the MP raises an error or returns an invalid
`Advice` object. Failures are recorded in the `Log` slot of the returned
[mse](https://msetool.openmse.com/reference/mse-class.md) object (see
[`Log()`](https://msetool.openmse.com/reference/Log.md)). The inputs of
the first failure of each MP are stored with the log entry. The
`MSEtool.DebugMP` option controls how many are stored:

- `options(MSEtool.DebugMP = "first")` (the default) stores the first
  failed call of each MP.

- `options(MSEtool.DebugMP = "all")` stores every failed call. This can
  make the `MSE` object much larger.

- `options(MSEtool.DebugMP = FALSE)` stores none.

## See also

[`Log()`](https://msetool.openmse.com/reference/Log.md),
[`Project()`](https://msetool.openmse.com/reference/Project.md),
[`SetMPArgs()`](https://msetool.openmse.com/reference/SetMPArgs.md)

## Examples

``` r
if (FALSE) { # \dontrun{
MyMP <- function(Data, Target = 0.5) {
  stop("something went wrong")
}
class(MyMP) <- 'mp'

Hist <- Simulate(SingleStockOM, nSim = 2)
MSE <- Project(Hist, MPs = 'MyMP')

d <- DebugMP(MSE)
d
d$Data
DebugMP(MSE, run = TRUE)
} # }
```
