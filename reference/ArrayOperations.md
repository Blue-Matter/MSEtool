# Perform Operations on Two Arrays

Multiply, divide, subtract, or add two arrays together.

## Usage

``` r
ArraySum(array1, array2)

ArrayDivide(array1, array2)

ArrayMultiply(array1, array2)

ArraySubtract(array1, array2)

ArrayExtend(array1, array2)

ArrayFill(object) <- value
```

## Arguments

- array1:

  An array with named dimensions.

- array2:

  An array with the same named dimensions as `array1`.

- object:

  An array with named dimensions

- value:

  An array with the same dimension names as `object`

## Value

The resulting array

## Details

The arrays must have the same named dimensions, but do not need to have
the same length for each dimension.

- `ArraySum`: Sum `array1` and `array2`

- `ArrayDivide`: Divide `array1` by `array2`. Division by zero returns
  `0`; `NA` values in either array remain `NA`.

- `ArrayMultiply`: Multiply `array1` and `array2`

- `ArraySubtract`: Subtract `array2` from `array1`

- `ArrayExtend`: extends the arrays to have matching dimensions (see
  [`Extend()`](https://msetool.openmse.com/reference/Extend.md))

- `ArrayFill`: Update array `object` with the values in `value`

## Examples

``` r

# Array with Sim, Year 
array1 <- array(1:20, 
                dim=c(2,5),
                dimnames = list(
                  Sim=1:2,
                  Year=2021:2025
                ))

array2 <- array(1:20, 
                dim=c(1,3),
                dimnames = list(
                  Sim=1,
                  Year=2024:2026
                ))

ArrayExtend(array1, array2)
#> $array1
#>    Year
#> Sim 2021 2022 2023 2024 2025 2026
#>   1    1    3    5    7    9    9
#>   2    2    4    6    8   10   10
#> 
#> $array2
#>    Year
#> Sim 2021 2022 2023 2024 2025 2026
#>   1    1    1    1    1    2    3
#>   2    1    1    1    1    2    3
#> 

ArraySum(array1, array2)
#>    Year
#> Sim 2021 2022 2023 2024 2025 2026
#>   1    2    4    6    8   11   12
#>   2    3    5    7    9   12   13
ArrayDivide(array1, array2)
#>    Year
#> Sim 2021 2022 2023 2024 2025     2026
#>   1    1    3    5    7  4.5 3.000000
#>   2    2    4    6    8  5.0 3.333333
ArrayMultiply(array1, array2)
#>    Year
#> Sim 2021 2022 2023 2024 2025 2026
#>   1    1    3    5    7   18   27
#>   2    2    4    6    8   20   30
ArraySubtract(array1, array2)
#>    Year
#> Sim 2021 2022 2023 2024 2025 2026
#>   1    0    2    4    6    7    6
#>   2    1    3    5    7    8    7



# Array with Age, Year 
array1 <- array(1:20, 
                dim=c(5,2),
                dimnames = list(
                  Age=1:5,
                  Year=2021:2022
                ))

array2 <- array(1:20, 
                dim=c(1,3),
                dimnames = list(
                  Age=1,
                  Year=2024:2026
                ))

ArrayExtend(array1, array2)
#> $array1
#>    Year
#> Age 2021 2022 2024 2025 2026
#>   1    1    6    6    6    6
#>   2    2    7    7    7    7
#>   3    3    8    8    8    8
#>   4    4    9    9    9    9
#>   5    5   10   10   10   10
#> 
#> $array2
#>    Year
#> Age 2021 2022 2024 2025 2026
#>   1    1    1    1    2    3
#>   2    1    1    1    2    3
#>   3    1    1    1    2    3
#>   4    1    1    1    2    3
#>   5    1    1    1    2    3
#> 

ArraySum(array1, array2)
#>    Year
#> Age 2021 2022 2024 2025 2026
#>   1    2    7    7    8    9
#>   2    3    8    8    9   10
#>   3    4    9    9   10   11
#>   4    5   10   10   11   12
#>   5    6   11   11   12   13
ArrayDivide(array1, array2)
#>    Year
#> Age 2021 2022 2024 2025     2026
#>   1    1    6    6  3.0 2.000000
#>   2    2    7    7  3.5 2.333333
#>   3    3    8    8  4.0 2.666667
#>   4    4    9    9  4.5 3.000000
#>   5    5   10   10  5.0 3.333333
ArrayMultiply(array1, array2)
#>    Year
#> Age 2021 2022 2024 2025 2026
#>   1    1    6    6   12   18
#>   2    2    7    7   14   21
#>   3    3    8    8   16   24
#>   4    4    9    9   18   27
#>   5    5   10   10   20   30
ArraySubtract(array1, array2)
#>    Year
#> Age 2021 2022 2024 2025 2026
#>   1    0    5    5    4    3
#>   2    1    6    6    5    4
#>   3    2    7    7    6    5
#>   4    3    8    8    7    6
#>   5    4    9    9    8    7


# ArrayFill

## Same dimensions
object <- array(NA, 
               dim=c(3,5),
               dimnames=list(Sim=1:3,
                             Year=2021:2025)
)

value <- array(1:2, 
               dim=c(1,2),
               dimnames=list(Sim=2,
                             Year=2022:2023)
)

ArrayFill(object) <- value
object
#>    Year
#> Sim 2021 2022 2023 2024 2025
#>   1   NA   NA   NA   NA   NA
#>   2   NA    1    2   NA   NA
#>   3   NA   NA   NA   NA   NA


## Extend Dimensions
object <- array(NA, 
                dim=c(3,5),
                dimnames=list(Sim=1:3,
                              Year=2021:2025)
)

value <- array(1:12, 
               dim=c(3,4),
               dimnames=list(Sim=1:3,
                             Year=c(2019, 2025:2027))
)

ArrayFill(object) <- value
object
#>    Year
#> Sim 2019 2021 2022 2023 2024 2025 2026 2027
#>   1    1   NA   NA   NA   NA    4    7   10
#>   2    2   NA   NA   NA   NA    5    8   11
#>   3    3   NA   NA   NA   NA    6    9   12
```
