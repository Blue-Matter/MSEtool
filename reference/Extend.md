# Extend an Array Along Named Dimensions

Extends an array with named dimensions to include all simulations, ages,
size classes, areas, and any missing years. Can also recurse into S4
objects and lists, or broadcast a tidy `data.frame`'s collapsed `Sim`
rows.

## Usage

``` r
Extend(
  array,
  nSim = NULL,
  AgeClasses = NULL,
  Classes = NULL,
  Years = NULL,
  Areas = NULL,
  default = NULL,
  backfill = FALSE,
  maintain_seasonal_pattern = TRUE,
  skip_data = TRUE,
  debug = FALSE
)

ExtendSims(array, nSim = NULL)

ExtendAges(array, AgeClasses = NULL)

ExtendClasses(array, Classes = NULL)

ExtendYears(
  array,
  Years = NULL,
  default = NULL,
  backfill = FALSE,
  maintain_seasonal_pattern = TRUE
)

ExtendAreas(array, Areas = NULL)
```

## Arguments

- array:

  An [`array()`](https://rdrr.io/r/base/array.html) with named
  dimensions including at least one of `Sim`, `Year`, `Age`, or `Area`.
  Alternatively, an S4 or [`list()`](https://rdrr.io/r/base/list.html)
  object, in which case the function recurses over all slots or elements
  and extends any named arrays; or a tidy `data.frame` with a `Sim`
  column, in which case it is passed to `ExtendSims()`. Any other object
  is returned unchanged.

- nSim:

  Integer. Total number of simulations, or `NULL` to skip.

- AgeClasses:

  Numeric vector of age classes, or `NULL` to skip.

- Classes:

  Numeric vector of size classes (length or weight bins), or `NULL` to
  skip.

- Years:

  Numeric vector of `Year` values to extend to, or `NULL` to skip.

- Areas:

  Numeric vector of area indices (`1:nArea`), or `NULL` to skip.

- default:

  Default fill value for forward-filled years. If `NULL` (default), the
  value from the most recent existing year is used.

- backfill:

  Logical. If `TRUE`, also back-fill years earlier than the earliest
  existing year. Default `FALSE`.

- maintain_seasonal_pattern:

  Logical. Seasonal models only. If `TRUE` fills in missing year values
  by matching those from the closest corresponding season (e.g.,
  maintains seasonal recruitment pattern)

- skip_data:

  `logical(1)` Skip any
  [data](https://msetool.openmse.com/reference/data-class.md) objects?
  Default `TRUE`

- debug:

  Logical. If `TRUE`, prints the class of each object as it is
  processed. Default `FALSE`.

## Value

The input object with dimensions extended as specified. The return type
matches the input type (array, S4, or list).

## Details

### ExtendSims

The `Sim` dimension must have length `1` or `nSim`. If length `1`, it is
replicated to length `nSim` with simulation 1 values copied to all
simulations. If already length `nSim`, the array is returned unchanged.

### ExtendAges

The `Age` dimension must have length `1` or `nAge`. If length `1`, it is
replicated to length `nAge` with the first age class copied to all ages.
If already length `nAge`, the array is returned unchanged.

### ExtendClasses

The `Class` dimension must have length `1` or `nClass`. If length `1`,
it is replicated to length `nClass` with class 1 values copied to all
classes. If already length `nClass`, the array is returned unchanged.

### ExtendYears

The `Year` dimension can be any length. If all values in `Years` are
already present, the array is returned unchanged. Otherwise missing
years are added by forward-filling from the most recent existing year,
back-filling from the earliest (if `backfill = TRUE`), or step-filling
for years within the existing range.

### ExtendAreas

The `Area` dimension must have length `1` or `nArea`. If length `1`, it
is replicated to length `nArea` with area 1 values copied to all areas.
If already length `nArea`, the array is returned unchanged.

`ExtendSims()` also accepts a tidy `data.frame` (e.g. from
`SBiomass(df = TRUE)` or similar accessors) with a `Sim` column.

## See also

`ExtendSims()`, `ExtendAges()`, `ExtendClasses()`, `ExtendYears()`,
`ExtendAreas()`

openMSE Technical Manual: [An Example
MSE](https://docs.openmse.com/start-example-mse.html)

## Examples

``` r
# ExtendSims
array <- array(c(0.5, 0.1),
               dim = c(1,2),
               dimnames = list(Sim = 1, Year=2025:2026)
)
Extend(array, nSim=5)
#>    Year
#> Sim 2025 2026
#>   1  0.5  0.1
#>   2  0.5  0.1
#>   3  0.5  0.1
#>   4  0.5  0.1
#>   5  0.5  0.1
ExtendSims(array, 5)
#>    Year
#> Sim 2025 2026
#>   1  0.5  0.1
#>   2  0.5  0.1
#>   3  0.5  0.1
#>   4  0.5  0.1
#>   5  0.5  0.1

# ExtendAges 
array <- array(c(0.5, 0.1),
               dim = c(2,1,2),
               dimnames = list(Sim = 1:2, Age=0, Year=2025:2026)
)
Extend(array, AgeClasses = 0:10)
#> , , Year = 2025
#> 
#>    Age
#> Sim   0   1   2   3   4   5   6   7   8   9  10
#>   1 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5
#>   2 0.1 0.1 0.1 0.1 0.1 0.1 0.1 0.1 0.1 0.1 0.1
#> 
#> , , Year = 2026
#> 
#>    Age
#> Sim   0   1   2   3   4   5   6   7   8   9  10
#>   1 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5
#>   2 0.1 0.1 0.1 0.1 0.1 0.1 0.1 0.1 0.1 0.1 0.1
#> 
ExtendAges(array, 0:10)
#> , , Year = 2025
#> 
#>    Age
#> Sim   0   1   2   3   4   5   6   7   8   9  10
#>   1 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5
#>   2 0.1 0.1 0.1 0.1 0.1 0.1 0.1 0.1 0.1 0.1 0.1
#> 
#> , , Year = 2026
#> 
#>    Age
#> Sim   0   1   2   3   4   5   6   7   8   9  10
#>   1 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5
#>   2 0.1 0.1 0.1 0.1 0.1 0.1 0.1 0.1 0.1 0.1 0.1
#> 


# ExtendYears

## Annual
array <- array(1:8,
  dim = c(2, 4),
  dimnames = list(
    Sim = 1:2,
    Year = c(1950, 1960, 1980, 2020)
  )
)
Years <- c(1940, 1955, 1965, 1985, 2025)
Extend(array, Years=Years)
#>    Year
#> Sim 1950 1955 1960 1965 1980 1985 2020 2025
#>   1    1    1    3    3    5    5    7    7
#>   2    2    2    4    4    6    6    8    8
ExtendYears(array, Years)
#>    Year
#> Sim 1950 1955 1960 1965 1980 1985 2020 2025
#>   1    1    1    3    3    5    5    7    7
#>   2    2    2    4    4    6    6    8    8

## Seasonal
array <- array(1:8,
  dim = c(2, 4),
  dimnames = list(
    Sim = 1:2,
    Year = c(1950, 1950.25, 1950.5, 1950.75)
  )
)
Years <- c(1945.25, 1960, 1975.5)
ExtendYears(array, Years)
#>    Year
#> Sim 1950 1950.25 1950.5 1950.75 1960 1975.5
#>   1    1       3      5       7    1      5
#>   2    2       4      6       8    2      6
```
