# Convert Between Lists and Arrays

Convert between lists of arrays and higher-dimensional arrays in a
predictable and efficient way.

## Usage

``` r
List2Array(x, name = "Fleet", dim1 = "Sim", pos = NULL)

Array2List(x, pos = 2, index = NULL)
```

## Arguments

- x:

  A list (for `List2Array`) or an array (for `Array2List`).

- name:

  Character string giving the name of the new dimension created by
  `List2Array`.

- dim1:

  Character string giving the name of the first dimension when combining
  a list of vectors. Defaults to `"Sim"`.

- pos:

  Integer or character specifying the position or name of the dimension
  to add (`List2Array`) or split (`Array2List`).

- index:

  Optional integer vector specifying which slices to extract in
  `Array2List`. Defaults to all slices.

## Value

- `List2Array()`: an array with one additional dimension

- `Array2List()`: a named list of arrays

## Details

These functions provide inverse operations for reshaping data between
list and array representations while preserving dimension structure and
dimnames.

**List2Array**

Combines a list of vectors or arrays into a single array by adding a new
dimension corresponding to list elements. All list elements must have
compatible dimensions. The new dimension has length equal to the length
of the list.

**Array2List**

Splits an array into a list by extracting slices along a specified
dimension. Each list element is an array with the remaining dimensions
preserved.

## Examples

``` r

x <- list(
  Cod = array(
    1:6,
    dim = c(2, 3),
    dimnames = list(
      Sim  = 1:2,
      Year = 2023:2025
    )
  ),
  Haddock = array(
    7:12,
    dim = c(2, 3),
    dimnames = list(
      Sim  = 1:2,
      Year = 2023:2025
    )
  )
)

array <- List2Array(x, name = "Stock", pos = 2)
dimnames(array)
#> $Sim
#> [1] "1" "2"
#> 
#> $Stock
#> [1] "Cod"     "Haddock"
#> 
#> $Year
#> [1] "2023" "2024" "2025"
#> 

Array2List(array) # convert back to x
#> $Cod
#>    Year
#> Sim 2023 2024 2025
#>   1    1    3    5
#>   2    2    4    6
#> 
#> $Haddock
#>    Year
#> Sim 2023 2024 2025
#>   1    7    9   11
#>   2    8   10   12
#> 
```
