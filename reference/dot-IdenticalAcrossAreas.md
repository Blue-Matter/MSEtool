# Check if an array is identical across a given dimension

Check if an array is identical across a given dimension

## Usage

``` r
.IdenticalAcrossAreas(array, area_dim)
```

## Arguments

- array:

  A named array.

- area_dim:

  `integer(1)`. Index of the dimension to check across.

## Value

`logical`. `TRUE` if all slices along `area_dim` are identical.
