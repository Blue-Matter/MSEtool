# Add or Drop Named Dimensions of an Array

Utilities to add or drop named dimensions from arrays.

## Usage

``` r
AddDimension(array, name, val = 1, pos = NULL)

DropDimension(array, name, warn = TRUE)
```

## Arguments

- array:

  An array with named dimensions.

- name:

  A single character string naming the dimension to add (`AddDimension`)
  or a character vector of dimension names to drop (`DropDimension`).

- val:

  Value(s) to assign as the dimname of the new dimension in
  `AddDimension`. Defaults to `1`.

- pos:

  Integer giving the position at which to insert the new dimension in
  `AddDimension`. Defaults to the last position.

- warn:

  Logical; if `TRUE`, warn when dropping a dimension of length \> 1.

## Value

An array with modified dimensions and updated `dimnames`.

## Details

**AddDimension**

Adds a new dimension to an array at position `pos` with the given `name`
and `val` as its dimname values. If the dimension name already exists,
the array is returned unchanged.

**DropDimension**

Drops one or more named dimensions from an array. All requested
dimensions must exist and at least one dimension must remain. Dimensions
of length \> 1 are sliced at their first index, with an optional
warning.

## Examples

``` r
# ---- Setup Array ----
Arr <- array(1:24, dim = c(2, 3, 4),
               dimnames = list(
                 Sim  = 1:2,
                 Age  = 0:2,
                 Year = 2020:2023
               ))

dim(Arr)
#> [1] 2 3 4

# ---- AddDimension ----

# Append an Area dimension at the end (default pos)
AddDimension(Arr, 'Area') |> Dim()
#>  Sim  Age Year Area 
#>    2    3    4    1 

# Append an Area dimension with two values
AddDimension(Arr, 'Area', val = 1:2) |> Dim()
#>  Sim  Age Year Area 
#>    2    3    4    2 

# Adding a dimension that already exists returns the array unchanged
AddDimension(Arr, 'Sim') |> Dim()
#>  Sim  Age Year 
#>    2    3    4 

# ---- DropDimension ----

# Drop a length-1 dimension (no warning)
Arr <- array(1:12, dim = c(1, 3, 4),
           dimnames = list(Sim = 1, Age = 0:2, Year = 2020:2023))

DropDimension(Arr, 'Sim')
#>    Year
#> Age 2020 2021 2022 2023
#>   0    1    4    7   10
#>   1    2    5    8   11
#>   2    3    6    9   12

# Drop a length > 1 dimension (warns by default)
DropDimension(Arr, 'Age')
#> ! Dimension(s) "Age" have length > 1 and will be sliced at index 1. Use `warn = FALSE` to suppress.
#>    Year
#> Sim 2020 2021 2022 2023
#>   1    1    4    7   10

# Suppress the warning
DropDimension(Arr, 'Age', warn = FALSE)
#>    Year
#> Sim 2020 2021 2022 2023
#>   1    1    4    7   10

# Drop multiple dimensions at once
DropDimension(Arr, c('Sim', 'Year'), warn = FALSE)
#> Age
#> 0 1 2 
#> 1 2 3 
```
