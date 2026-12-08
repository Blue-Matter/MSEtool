# Named Dimensions of an Object

A wrapper for [`base::dim`](https://rdrr.io/r/base/dim.html) that names
the returned dimensions by the dimension names (if applicable).

## Usage

``` r
Dim(x)
```

## Arguments

- x:

  an R object, for example a matrix, array or data frame.

## Value

An integer vector of dimensions, named by the dimension names when `x`
has them, or `NULL` if `x` has no dimensions.

## Examples

``` r
MyArray <- array(1:6,
  dim = c(6, 2),
  dimnames = list(
    Age = 1:6,
    Year = c(2025, 2026)
  )
)
Dim(MyArray)
#>  Age Year 
#>    6    2 
```
