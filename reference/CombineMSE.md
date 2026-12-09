# Combine Multiple `mse` Objects Across Simulations or MPs

Combines a list of
[mse](https://msetool.openmse.com/reference/mse-class.md) objects into a
single `MSE` object:

- `CombineMSE()` concatenates every simulation-indexed array along the
  `Sim` dimension. All elements of `MSE_List` must share the same MPs
  (same names, same order), the same stock names, and the same
  historical/projection years.

- `CombineMP()` concatenates every MP-indexed array along the `MP`
  dimension. All elements of `MSE_List` must share the same OM (number
  of simulations), the same stock names, and the same
  historical/projection years.

## Usage

``` r
CombineMSE(MSE_List, silent = FALSE)

CombineMP(MSE_List, silent = FALSE)
```

## Arguments

- MSE_List:

  A list of [mse](https://msetool.openmse.com/reference/mse-class.md)
  objects.

- silent:

  Logical. Suppress the summary message. Default `FALSE`.

## Value

A single [mse](https://msetool.openmse.com/reference/mse-class.md)
object spanning all simulations in `MSE_List`.

## See also

[`CombineOMs()`](https://msetool.openmse.com/reference/CombineOMs.md),
[`CombineFleets()`](https://msetool.openmse.com/reference/CombineFleets.md)

openMSE Technical Manual: [Several Operating
Models](https://docs.openmse.com/results-performance-metrics.html#sec-performance-multiple-oms)
