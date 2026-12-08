# Convert Between Arrays and Data Frames

`Array2DF()` converts a matrix or array to a tidy data frame, with
dimension names mapped to columns (`Sim`, `Stock`, `Age`, `Year`,
`Fleet`, `Area`) and values in a `Value` column. Numeric columns are
coerced with [`as.numeric()`](https://rdrr.io/r/base/numeric.html);
`Stock` and `Fleet` are returned as ordered factors.

## Usage

``` r
Array2DF(array)

DF2Array(DF)
```

## Arguments

- array:

  A `matrix` or `array` object.

- DF:

  A `data.frame` containing a `Value` column and at least one dimension
  column (`Sim`, `Stock`, `Age`, `Year`, `Fleet`, `Area`).

## Value

- `Array2DF()` returns a `data.frame` with one row per array element and
  one column per dimension plus a `Value` column.

- `DF2Array()` returns a named `array` whose dimensions and dimnames are
  derived from the unique values of the dimension columns in `DF`.

## Details

`DF2Array()` is the inverse: it reshapes a tidy data frame back into a
named array, using any columns whose names match `Sim`, `Stock`, `Age`,
`Year`, `Fleet`, or `Area` as array dimensions.

## Examples

``` r
# Round-trip: array -> data frame -> array
a <- array(1:24, dim = c(2, 3, 4),
           dimnames = list(Sim = 1:2, Year = 1:3, Age = 1:4))
df <- Array2DF(a)
df
#> # A tibble: 24 × 4
#>      Sim  Year   Age Value
#>    <dbl> <dbl> <dbl> <dbl>
#>  1     1     1     1     1
#>  2     1     1     2     7
#>  3     1     1     3    13
#>  4     1     1     4    19
#>  5     1     2     1     3
#>  6     1     2     2     9
#>  7     1     2     3    15
#>  8     1     2     4    21
#>  9     1     3     1     5
#> 10     1     3     2    11
#> # ℹ 14 more rows
DF2Array(df)
#> , , Year = 1
#> 
#>    Age
#> Sim 1  2 3  4
#>   1 1 13 3 15
#>   2 7 19 9 21
#> 
#> , , Year = 2
#> 
#>    Age
#> Sim  1  2 3  4
#>   1  5 17 2 14
#>   2 11 23 8 20
#> 
#> , , Year = 3
#> 
#>    Age
#> Sim  1  2  3  4
#>   1  4 16  6 18
#>   2 10 22 12 24
#> 
```
