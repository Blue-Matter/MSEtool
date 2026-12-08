# Create a Named List

Creates a named list of a given length, optionally filling every element
with the same value. A thin convenience wrapper around
[`stats::setNames()`](https://rdrr.io/r/stats/setNames.html) and
[`base::vector()`](https://rdrr.io/r/base/vector.html).

## Usage

``` r
MakeNamedList(nms, value = NULL)
```

## Arguments

- nms:

  `character` vector of names for the list elements.

- value:

  Optional. A single value assigned to every element. When `NULL`
  (default), all elements are initialised to `NULL`.

## Value

A named list of length `length(nms)`. If `value` is supplied, every
element is set to `value`; otherwise every element is `NULL`.

## Examples

``` r
# Empty named list
MakeNamedList(c("a", "b", "c"))
#> $a
#> NULL
#> 
#> $b
#> NULL
#> 
#> $c
#> NULL
#> 

# Named list with a common value
MakeNamedList(c("x", "y"), value = 0)
#> $x
#> [1] 0
#> 
#> $y
#> [1] 0
#> 
```
