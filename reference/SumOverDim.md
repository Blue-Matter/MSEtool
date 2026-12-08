# Sum over named array dimensions

Convenience wrappers for summing an array over a specific named
dimension. These functions provide fast, explicit alternatives to
[`apply()`](https://rdrr.io/r/base/apply.html) when working with
multi-dimensional arrays that use named dimensions.

## Usage

``` r
SumOverAge(x)

SumOverArea(x)

SumOverClass(x)

SumOverFleet(x)

SumOverStock(x)

SumOverYear(x)
```

## Arguments

- x:

  An array. If the requested dimension is named, it will be summed out;
  otherwise the last dimension is used as a fallback.

## Value

An array with the specified dimension removed. Dimension names are
preserved where possible.

## Details

If the requested dimension name is present in `names(dimnames(x))`, that
dimension is summed out. If the dimension is not named (or `x` has no
dimension names), the **last dimension** of the array is summed by
default.

### Exported functions

- `SumOverAge()` – sum over the `"Age"` dimension

- `SumOverArea()` – sum over the `"Area"` dimension

- `SumOverClass()` – sum over the `"Class"` dimension

- `SumOverFleet()` – sum over the `"Fleet"` dimension

- `SumOverStock()` – sum over the `"Stock"` dimension

- `SumOverYear()` – sum over the `"Year"` dimension
