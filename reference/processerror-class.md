# The `processerror` S4 Class

Defines process error in the numbers-at-age of a
[stock](https://msetool.openmse.com/reference/stock-class.md) object:
multiplicative deviations applied to the numbers in each age class at
the start of each time step, after survival and ageing. Objects are
typically created via
[`ProcessError()`](https://msetool.openmse.com/reference/ProcessError.md),
which documents all parameters. This object is optional: when empty, the
numbers-at-age have no process error.

## Slots

- `SD`:

  `array` or `NULL`. Standard deviation of the log deviations,
  `[Sim, Age]` after
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md).

- `AC`:

  `array` or `NULL`. Lag-1 (annual) autocorrelation of the log
  deviations, `[Sim, Age]` after
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md).

- `TruncSD`:

  `numeric(1)` or `NULL`. Number of standard deviations at which the log
  deviations are truncated.

- `NDevHist`:

  `array` or `NULL`. Deviations in the historical time steps,
  `[Sim, Age, Year]`.

- `NDevProj`:

  `array` or `NULL`. Deviations in the projection time steps,
  `[Sim, Age, Year]`.

- `Misc`:

  `list`. Used internally.

## See also

- [`ProcessError()`](https://msetool.openmse.com/reference/ProcessError.md)
  for the constructor and accessor functions.

- [`Stock()`](https://msetool.openmse.com/reference/Stock.md) for the
  enclosing stock constructor.
