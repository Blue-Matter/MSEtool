# Process Error Constructor and Accessors

Construct a
[processerror](https://msetool.openmse.com/reference/processerror-class.md)
object defining process error in the numbers-at-age of a
[stock](https://msetool.openmse.com/reference/stock-class.md), or access
and replace the `ProcessError` slot of a
[stock](https://msetool.openmse.com/reference/stock-class.md) and its
individual slots. `ProcessError` is optional; when empty, the
numbers-at-age have no process error.

## Usage

``` r
ProcessError(
  SD = NULL,
  AC = NULL,
  TruncSD = NULL,
  NDevHist = NULL,
  NDevProj = NULL
)

ProcessError(x) <- value

NDevHist(x)

NDevHist(x) <- value

NDevProj(x)

NDevProj(x) <- value
```

## Arguments

- SD:

  `numeric` or `NULL`. Standard deviation of the log deviations. A
  scalar, a vector with one value per age class, or a `[Sim, Age]`
  array. If `NULL` (default), calculated by age from `NDevHist` if it is
  supplied, otherwise `0`. An object that contains `ProcessError`
  objects returns them; see *Pass-Through Access*.

- AC:

  `numeric` or `NULL`. Lag-1 (annual) autocorrelation of the log
  deviations, in the same formats as `SD`. If `NULL` (default),
  calculated by age from `NDevHist` if it is supplied, otherwise `0`.

- TruncSD:

  `numeric(1)` or `NULL`. Number of standard deviations at which the log
  deviations are truncated. If `NULL` (default), `3`.

- NDevHist:

  `array` or `NULL`. Deviations in the historical time steps,
  `[Sim, Age, Year]` or `[Age, Year]`. `NA` values are generated.

- NDevProj:

  `array` or `NULL`. Deviations in the projection time steps,
  `[Sim, Age, Year]` or `[Age, Year]`. `NA` values are generated.

- x:

  A
  [processerror](https://msetool.openmse.com/reference/processerror-class.md)
  object for slot accessors, or an object that contains `ProcessError`
  objects for `ProcessError<-` (see *Pass-Through Access*).

- value:

  For `ProcessError<-`: a
  [processerror](https://msetool.openmse.com/reference/processerror-class.md)
  object, or a list of them named by stock. For `NDevHist<-` and
  `NDevProj<-`: an array of deviations.

## Value

- `ProcessError()` returns a
  [processerror](https://msetool.openmse.com/reference/processerror-class.md)
  object. If `SD` contains `ProcessError` objects, returns them (see
  *Pass-Through Access*).

- `ProcessError<-` returns `x` with the `ProcessError` slot replaced.

- `NDevHist()` and `NDevProj()` return the deviations.

- `NDevHist<-` and `NDevProj<-` return `x` with the slot updated and the
  object re-validated.

## Details

### Dynamics

The deviation for age class `a` in time step `y` multiplies the numbers
in age class `a` at the start of time step `y`, after survival from the
previous time step and the accumulation of the plus group, and before
movement among areas. Deviations of the youngest age class are not used
(recruitment deviations are set in
[`SRR()`](https://msetool.openmse.com/reference/SRR.md)), nor are those
of the first historical time step, whose numbers are set by the initial
conditions.

Reference points, per-recruit and equilibrium calculations do not
include process error. The dynamic unfished conditions include it.

### Generated Deviations

Deviations not supplied (`NULL` or `NA`) are generated for each age
class as a truncated, bias-corrected (mean 1) lognormal AR(1) process
with standard deviation `SD` and autocorrelation `AC`, continuing from
any supplied deviations, as for recruitment deviations
([`GenRecDevs()`](https://msetool.openmse.com/reference/GenRecDevs.md)).
In seasonal models one deviation is generated per calendar year and
applied in its first time step. When `SD` is `0` for all age classes and
no deviations are supplied, the stock has no process error.

### Slot Accessors

    SD(pe)       <- 0.2
    AC(pe)       <- 0.5
    TruncSD(pe)  <- 2
    NDevHist(pe) <- my_hist_array
    NDevProj(pe) <- NULL

## Pass-Through Access

When `SD` is an object that contains `ProcessError` objects,
`ProcessError()` returns them instead of constructing a new object:

- a [stock](https://msetool.openmse.com/reference/stock-class.md)
  object: its `ProcessError` slot.

- an [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object, or a
  list of [stock](https://msetool.openmse.com/reference/stock-class.md)
  objects: a list with the `ProcessError` slot of each stock.

- a [data](https://msetool.openmse.com/reference/data-class.md) or
  [obs](https://msetool.openmse.com/reference/obs-class.md) object, or a
  [lifehistorydata](https://msetool.openmse.com/reference/lifehistorydata-class.md)
  or
  [lifehistoryobs](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
  object or a list of them: the `ProcessError` slot of the life-history
  information.

`ProcessError(x) <- value` replaces the slot of a
[stock](https://msetool.openmse.com/reference/stock-class.md),
[om](https://msetool.openmse.com/reference/om-class.md),
[data](https://msetool.openmse.com/reference/data-class.md),
[obs](https://msetool.openmse.com/reference/obs-class.md),
[lifehistorydata](https://msetool.openmse.com/reference/lifehistorydata-class.md),
or
[lifehistoryobs](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
object, or of each object in a list of them. When `x` has more than one
stock, `value` must be a list named by stock (see
[`StockNames()`](https://msetool.openmse.com/reference/Names.md)). The
slot cannot be replaced in a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object,
because it was used to simulate the historical dynamics.

## See also

- [processerror](https://msetool.openmse.com/reference/processerror-class.md)
  for the class definition.

- [`SRR()`](https://msetool.openmse.com/reference/SRR.md) for
  recruitment deviations.

- [`Stock()`](https://msetool.openmse.com/reference/Stock.md) for the
  enclosing stock constructor.

## Examples

``` r
pe <- ProcessError(SD = 0.2, AC = 0.3)
Stock <- Stock(ProcessError = pe)
ProcessError(Stock)
#> 
#> ── A  `?MSEtool::processerror-class()` Object ──
#> 
#> `SD`: 0.2
#> `AC`: 0.3
#> `TruncSD`: not specified
#> 
#> `NDevHist`: not specified
#> `NDevProj`: not specified
```
