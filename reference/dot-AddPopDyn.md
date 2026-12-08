# Add Population Dynamics Data to a Data Object

Populates `Data@Misc$DataOM` with the requested slots of `Hist` for
simulation `sim`. During projections (`Year` supplied), time-series
slots are trimmed to time steps before `Year`. Invalid slot names are
ignored (they are reported by `.CheckDataOM()`).

## Usage

``` r
.AddPopDyn(
  Data,
  Hist,
  sim,
  Year = NULL,
  Years = NULL,
  mp = 1,
  DataOM = NULL,
  PopDyn = .BuildDataOM(Hist, sim, Year, Years, DataOM)
)
```

## Arguments

- Data:

  A `Data` S4 object.

- Hist:

  A [`Hist()`](https://msetool.openmse.com/reference/Hist.md) object
  containing population dynamics.

- sim:

  Integer. Current simulation index.

- Year:

  Numeric or `NULL`. Current projection time step. `NULL` for historical
  data (no trimming).

- Years:

  Numeric vector or `NULL`. All projection time steps. Used to gate
  one-time warnings.

- mp:

  Integer. Current MP index. Not currently used.

- DataOM:

  `NULL`, `TRUE`, or a character vector of `hist` slot paths, as
  returned by
  [`.ResolveDataOM()`](https://msetool.openmse.com/reference/dot-ResolveDataOM.md).

- PopDyn:

  Optional result of `.BuildDataOM()` for the same arguments, reused
  across stocks.

## Value

The `Data` object, with `Data@Misc$DataOM` set to a
[hist](https://msetool.openmse.com/reference/hist-class.md) object, or
removed if `DataOM` is `NULL`.
