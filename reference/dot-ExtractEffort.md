# Extract effort as array or data frame

Retrieves the `Effort` slot from a
[fleet](https://msetool.openmse.com/reference/fleet-class.md),
[effort](https://msetool.openmse.com/reference/effort-class.md),
[obs](https://msetool.openmse.com/reference/obs-class.md), or
[mse](https://msetool.openmse.com/reference/mse-class.md) object,
optionally converting it to a tidy `data.frame`. Users should typically
call `Effort(object, df = TRUE)` rather than this function directly.

## Usage

``` r
.ExtractEffort(object, df = FALSE)
```

## Arguments

- object:

  A [fleet](https://msetool.openmse.com/reference/fleet-class.md),
  [effort](https://msetool.openmse.com/reference/effort-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md),
  [obs](https://msetool.openmse.com/reference/obs-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- df:

  Logical. If `FALSE` (default) the raw `Effort` array slot is returned.
  If `TRUE` a tidy `data.frame` with columns `Sim`, `Year`, `Value`, and
  `Variable = "Effort"` is returned. Note that `df = TRUE` is only
  supported for
  [hist](https://msetool.openmse.com/reference/hist-class.md) and
  [mse](https://msetool.openmse.com/reference/mse-class.md) objects; for
  [fleet](https://msetool.openmse.com/reference/fleet-class.md),
  [effort](https://msetool.openmse.com/reference/effort-class.md), and
  [obs](https://msetool.openmse.com/reference/obs-class.md) objects the
  array is always returned regardless of `df`.

## Value

A numeric array (`df = FALSE`), or a `data.frame` (`df = TRUE`) with
columns `Sim`, `Year`, `Fleet`, `Value`, and `Variable` and in case of
[mse](https://msetool.openmse.com/reference/mse-class.md) objects, a
column `MP`.

- `df = FALSE` — the raw `Effort` slot (usually an array)

- `df = TRUE` — a tidy `data.frame` with columns `Sim`, `Year`,
  `Period`, `Fleet`, `MP` (MSE only), `Value` and `Variable`.

## See also

[`Effort()`](https://msetool.openmse.com/reference/Effort.md)
