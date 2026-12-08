# Identify slots in an S4 object that vary across 'Sim' slices

Recursively inspects S4 objects, lists, and arrays to find all slots (or
named list elements) that contain values varying along the "Sim"
dimension. Complements
[`.IdenticalSims()`](https://msetool.openmse.com/reference/dot-IdenticalSims.md).

## Usage

``` r
.VaryingSims(object, ignore = NULL, path = NULL)
```

## Arguments

- object:

  An S4 object, list, or array to inspect.

- ignore:

  Character vector of slot names to skip.

- path:

  Character; internal use — tracks the slot path for reporting.

## Value

A character vector of dot-separated slot paths that vary across
simulations (e.g. `"Fleet@Effort"`, `"Stock@Growth@Linf"`). Returns an
empty character vector if nothing varies.
