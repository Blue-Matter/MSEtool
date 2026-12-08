# Transpose a Nested Named List

Reverses the nesting order of a two-level named list, swapping the first
and second level keys. For example, a list structured as
`list[[stock]][[fleet]]` becomes `list[[fleet]][[stock]]`.

## Usage

``` r
.ReverseList(ls)
```

## Arguments

- ls:

  A named list of named lists, where all inner lists share the same
  names.

## Value

A named list with nesting levels transposed.

## Details

Returns `ls` unchanged if all elements are `NULL`.

## References

Adapted from <https://stackoverflow.com/questions/15263146>
