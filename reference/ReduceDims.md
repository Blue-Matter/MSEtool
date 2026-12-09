# Reduce redundant Sim, Year, and Age dimensions in arrays

Reduce the size of array-like objects by collapsing dimensions (`Sim`,
`Year`, and/or `Age`) when their values are identical across that
dimension. The function works recursively on S4 objects and lists,
applying the reduction to all array-valued components.

## Usage

``` r
ReduceDims(
  array,
  IncSim = TRUE,
  IncAge = FALSE,
  IncYear = FALSE,
  debug = FALSE
)
```

## Arguments

- array:

  An array, list, or S4 object. For non-array objects, the function is
  applied recursively to all components or slots.

- IncSim:

  Logical; reduce the `Sim` dimension if present and all simulations are
  identical.

- IncAge:

  Logical; reduce the `Age` dimension if present and all ages are
  identical.

- IncYear:

  Logical; reduce the `Year`dimension if present and all years are
  identical or by keeping only unique years.

- debug:

  Logical. Print debug messages?

## Value

An object of the same class as `array`, with reduced dimensions where
applicable.

## Details

Reduction is controlled independently for each supported dimension. If a
dimension is excluded or not present, it is left unchanged.

For arrays, the function detects dimensions named `Sim`, `Age`, and
`Year`. If enabled, dimensions are reduced as follows:

- `Sim`: kept at length 1 when all simulations are identical.

- `Age`: kept at length 1 when all ages are identical.

- `Year`: kept at length 1 when all years are identical; otherwise, only
  unique years are retained.

## See also

[`ReduceNSim()`](https://msetool.openmse.com/reference/ReduceNSim.md)

openMSE Technical Manual: [An Example
MSE](https://docs.openmse.com/start-example-mse.html)
