# Recursively assign year dimnames to arrays within an object

Traverses S4 objects, lists, and arrays recursively. For any array with
a `"Year"` dimension whose dimnames contain `NA`s, replaces those
dimnames with values from `Years`. Leaves all other objects unchanged.

## Usage

``` r
.AddYearDimnames(object, Years)
```

## Arguments

- object:

  An S4 object, list, array, or atomic vector.

- Years:

  Numeric vector of year values to assign to `"Year"` dimnames.

## Value

`object` with `"Year"` dimnames populated wherever they were `NA`.
