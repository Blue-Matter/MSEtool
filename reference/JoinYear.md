# Join Two Objects Along the Year Dimension

Recursively combines two objects of the same structure by appending
`object2` after `object1` along the year dimension. Handles S4 objects,
lists, named arrays, and numeric vectors. Intended for joining early and
late year segments of MSEtool data objects (e.g. historical and
projection periods).

## Usage

``` r
JoinYear(object1, object2)
```

## Arguments

- object1:

  The earlier object. Must have years that precede those in `object2`.
  Can be an S4 object, a `list`, a named `array` with a `"Year"`
  dimension, a `data.frame` with a `Year` column, or a `numeric` vector.

- object2:

  The later object with the same structure as `object1`. Its years must
  be strictly greater than those in `object1`.

## Value

An object of the same class and structure as `object1`, with `object2`
appended along the year dimension. Non-array, non-numeric, and non-list
slots or elements are returned unchanged from `object1`.

## Details

`JoinYear` recurses through the structure of `object1` and `object2` in
parallel, dispatching on the type of each element:

- **S4 objects** — each slot is processed recursively via
  [`Recall()`](https://rdrr.io/r/base/Recall.html). If a slot is `NULL`
  on `object1` but populated on `object2` (e.g. `Advice` during the
  historical period, before any MP has run), the joined result is
  `object2`'s value rather than `NULL`.

- **Lists** — each element is processed recursively via
  [`Recall()`](https://rdrr.io/r/base/Recall.html).

- **Named arrays with a `"Year"` dimension** — joined along the year
  axis using
  [`abind::abind()`](https://rdrr.io/pkg/abind/man/abind.html). An error
  is thrown if years are not strictly increasing across `object1` and
  `object2`.

- **Data frames with a `Year` column** — rows of `object2` are appended
  to `object1` with [`rbind()`](https://rdrr.io/r/base/cbind.html),
  matching columns by name. An error is thrown if the latest year in
  `object1` is not earlier than the earliest year in `object2`.
  Identical data frames, and data frames without a `Year` column, are
  returned unchanged from `object1`; a zero-row `object1` returns
  `object2`.

- **Numeric vectors** — if `object1` and `object2` are identical (e.g.
  static per-fleet metadata such as a `compdata`'s `Classes` bin
  boundaries, unchanged between the historical and projection segments),
  `object1` is returned as-is rather than duplicated. Otherwise the two
  are concatenated with [`c()`](https://rdrr.io/r/base/c.html). If all
  values exceed 1000 (i.e. are likely calendar years), strict
  monotonicity is checked and an error is thrown if the combined
  sequence is not increasing.

- **All other types** — returned unchanged from `object1`.

## Error handling

If years are not strictly increasing across the two objects,
[`cli::cli_abort()`](https://cli.r-lib.org/reference/cli_abort.html) is
called with a diagnostic message showing the year values from both
objects and a hint that the arguments may be in the wrong order.

## See also

[`abind::abind()`](https://rdrr.io/pkg/abind/man/abind.html)
