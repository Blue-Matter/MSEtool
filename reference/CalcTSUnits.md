# Convert Between Season Count and Time Unit Labels

Two complementary functions for converting between the integer number of
seasons per year and the corresponding time unit label used throughout
the package:

## Usage

``` r
CalcTSUnits(Seasons)

CalcSeasons(Units)
```

## Arguments

- Seasons:

  Integer. Number of seasons per year. Must be one of `1`, `2`, `4`,
  `12`, `52`, or `365`. `NULL` is treated as `1` (annual).
  (`CalcTSUnits()` only.)

- Units:

  Character. Time unit label. Case-insensitive. Must be one of `"year"`,
  `"half-year"`, `"quarter"`, `"month"`, or `"week"`. (`CalcSeasons()`
  only.)

## Value

- `CalcTSUnits()`: a character string time unit label.

- `CalcSeasons()`: an integer season count.

## Details

- `CalcTSUnits()`: converts a season count to a time unit label string.

- `CalcSeasons()`: converts a time unit label string to a season count.

Supported conversions:

|         |               |
|---------|---------------|
| Seasons | Units         |
| 1       | `"year"`      |
| 2       | `"half-year"` |
| 4       | `"quarter"`   |
| 12      | `"month"`     |
| 52      | `"week"`      |
| 365     | `"day"`       |

## See also

[`CalcYears()`](https://msetool.openmse.com/reference/Years.md)

## Examples

``` r
CalcTSUnits(1)    # "year"
#> [1] "year"
CalcTSUnits(4)    # "quarter"
#> [1] "quarter"
CalcTSUnits(NULL) # "year"
#> [1] "year"

CalcSeasons("year")    # 1
#> [1] 1
CalcSeasons("Quarter") # 4
#> [1] 4
```
