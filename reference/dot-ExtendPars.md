# Extend All Parameter Arrays to Consistent Dimensions

Determines the union of `Sim`, `Year`, and optionally `Area` dimension
values across all elements of `Pars`, then calls
[`Extend()`](https://msetool.openmse.com/reference/Extend.md) on each to
ensure consistent extents across the list.

## Usage

``` r
.ExtendPars(Pars)
```

## Arguments

- Pars:

  Named list of structured parameter arrays.

## Value

`Pars` with all arrays extended to consistent dimensions.
