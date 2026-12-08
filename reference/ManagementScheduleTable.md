# Build a markdown table of the TAC calculation/implementation schedule

Shows which projection years are management years (years in which an MP
is actually called) and which calendar year of data the `DataLag` rule
calls for at each one. See
[`DataLag()`](https://msetool.openmse.com/reference/DataLag.md) for a
full explanation of what the data lag means and how the data year for a
given management year is worked out in practice.

## Usage

``` r
ManagementScheduleTable(
  FirstYear,
  DataLag,
  Interval,
  nYears = Interval * 2 + 1,
  print = TRUE
)
```

## Arguments

- FirstYear:

  Numeric, or an
  [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object. If
  numeric, the first implementation year (the first management year). If
  an `om` object, `FirstYear`, `DataLag`, and `Interval` are derived
  from it (`MPStartYear` if set, otherwise `CurrentYear + 1`;
  [`DataLag()`](https://msetool.openmse.com/reference/DataLag.md); and
  [`Interval()`](https://msetool.openmse.com/reference/Interval.md)),
  and the corresponding arguments below are ignored.

- DataLag:

  Numeric. Years of data lag applied at each management year.

- Interval:

  Numeric. Management update interval, in years.

- nYears:

  Integer. Number of implementation years to show. Default shows 3 full
  management cycles.

- print:

  Logical. Print the data.frame to console with
  [`cat()`](https://rdrr.io/r/base/cat.html)?

## Value

if `print = TRUE` invisibly returns the underlying data.frame, and
[`cat()`](https://rdrr.io/r/base/cat.html)s a markdown table. If
`print == FALSE`, returns the data.frame

## Details

The "DataYear used" column follows the `DataLag` rule described in
[`DataLag()`](https://msetool.openmse.com/reference/DataLag.md): for
each management year, the data year is one year before it, shifted back
by a further `DataLag` years. See
[`DataLag()`](https://msetool.openmse.com/reference/DataLag.md) for how
this interacts with `MPStartYear` and `InterimAdvice`.

## See also

[`DataLag()`](https://msetool.openmse.com/reference/DataLag.md) for what
the data lag means and how it is applied,
[`Interval()`](https://msetool.openmse.com/reference/Interval.md) for
the management update frequency.
