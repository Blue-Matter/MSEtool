# Default Ages and Years

Convenience functions that return a sensible default when their argument
is `NULL`. Used internally to allow optional `Ages` and `Years`
arguments throughout the package without requiring callers to always
supply them.

## Usage

``` r
DefaultAges(Ages = NULL)

DefaultYears(Years = NULL)
```

## Arguments

- Ages:

  An [ages](https://msetool.openmse.com/reference/ages-class.md) object,
  or `NULL` (default).

- Years:

  Numeric vector of years, or `NULL` (default).

## Value

- `DefaultAges()`: an
  [ages](https://msetool.openmse.com/reference/ages-class.md) object.

- `DefaultYears()`: a numeric vector of integer years.

## Details

- `DefaultAges()`: returns `Ages` unchanged if supplied, otherwise
  creates an [ages](https://msetool.openmse.com/reference/ages-class.md)
  object with `MaxAge = 10` via
  [`Ages()`](https://msetool.openmse.com/reference/Ages.md).

- `DefaultYears()`: returns `Years` unchanged if supplied, otherwise
  generates an annual sequence from 1950 to five years beyond the
  current calendar year.

## See also

[`Ages()`](https://msetool.openmse.com/reference/Ages.md),
[ages](https://msetool.openmse.com/reference/ages-class.md)

## Examples

``` r
DefaultAges()
#> 
#> ── An `?MSEtool::ages-class()` Object ──
#> 
#> `MinAge`: 0
#> `MaxAge`: 10
#> `Units`: "year"
#> `PlusGroup`: TRUE
#> `Classes`: "0", "1", "2", "3", "4", "5", "6", "7", "8", "9", and "10+"
DefaultYears()
#>  [1] 1950 1951 1952 1953 1954 1955 1956 1957 1958 1959 1960 1961 1962 1963 1964
#> [16] 1965 1966 1967 1968 1969 1970 1971 1972 1973 1974 1975 1976 1977 1978 1979
#> [31] 1980 1981 1982 1983 1984 1985 1986 1987 1988 1989 1990 1991 1992 1993 1994
#> [46] 1995 1996 1997 1998 1999 2000 2001 2002 2003 2004 2005 2006 2007 2008 2009
#> [61] 2010 2011 2012 2013 2014 2015 2016 2017 2018 2019 2020 2021 2022 2023 2024
#> [76] 2025 2026 2027 2028 2029 2030 2031
```
