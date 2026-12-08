# Identify Unique Year Slices in an Array

Returns the indices of years whose values differ from the preceding
year, by comparing adjacent slices along the `Year` dimension. Used to
detect whether an array is constant over time, which can be exploited to
skip redundant computation.

## Usage

``` r
.UniqueYears(array)
```

## Arguments

- array:

  A named-dimnames array with an optional `"Year"` dimension.

## Value

An integer vector of year indices where the slice differs from the
previous year, `1` if there is only one year, or `NULL` if no `Year`
dimension exists. Throws an error if `array` is not an array.

## Details

Returns `NULL` if the array has no `Year` dimension, and `1` if the
`Year` dimension has length 1.
