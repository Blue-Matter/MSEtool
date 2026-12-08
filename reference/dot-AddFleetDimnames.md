# Recursively assign fleet dimnames to arrays within an object

Traverses S4 objects, lists, and arrays recursively. For any array with
a `"Fleet"` dimension whose dimnames contain `NA`s or are missing,
replaces those dimnames with values from `FleetNames`. Leaves all other
objects unchanged.

## Usage

``` r
.AddFleetDimnames(object, FleetNames)
```

## Arguments

- object:

  An S4 object, list, array, or atomic vector.

- FleetNames:

  Character vector of names to assign to `"Fleet"` dimension.

## Value

`object` with `"Fleet"` dimnames populated wherever they were `NA`.
