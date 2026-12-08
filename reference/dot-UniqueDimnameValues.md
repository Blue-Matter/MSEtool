# Extract Unique Dimname Values Across a List of Arrays

Returns a list of unique dimension label vectors, one per dimension,
computed across all arrays in `ParsList`. Assumes all arrays have the
same rank.

## Usage

``` r
.UniqueDimnameValues(ParsList)
```

## Arguments

- ParsList:

  A list of arrays all having the same number of dimensions.

## Value

A list of length `ndim`, where each element is a character vector of
unique labels for that dimension across all arrays in `ParsList`.
