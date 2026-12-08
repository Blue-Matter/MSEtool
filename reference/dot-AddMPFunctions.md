# Attach MP Functions to an `mse` Object

Wraps any legacy `"MP"` functions via
[`.WrapLegacyMP()`](https://msetool.openmse.com/reference/dot-WrapLegacyMP.md)
so they can be called by the new pipeline, then wraps each in a
self-contained environment via
[`.MakeSelfContained()`](https://msetool.openmse.com/reference/dot-MakeSelfContained.md)
and stores them in `MSE@MPs`.

## Usage

``` r
.AddMPFunctions(MSE, MPs)
```

## Arguments

- MSE:

  An [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- MPs:

  Named list of MP functions (from
  [`.ResolveMPs()`](https://msetool.openmse.com/reference/dot-ResolveMPs.md)),
  or a character vector of MP function names.

## Value

`MSE` with `MSE@MPs` populated by valid, self-contained MP functions,
named as in `MPs`.
