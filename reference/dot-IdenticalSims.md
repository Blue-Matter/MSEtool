# Check if all 'Sim' slices in an object are identical

Recursively checks S4 objects, lists, and arrays to determine if all
values along the "Sim" dimension are identical. Returns `FALSE`
immediately if a discrepancy is found.

## Usage

``` r
.IdenticalSims(object, ignore = NULL, debug = FALSE)
```

## Arguments

- object:

  An S4 object, list, or array to check

- ignore:

  Character vector of slots to ignore (for S4 objects).

- debug:

  Logical; if `TRUE`, prints debug information for each slot or element.

## Value

Logical `TRUE` if all 'Sim' slices are identical, `FALSE` otherwise.
