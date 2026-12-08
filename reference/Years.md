# Time Steps of an Operating Model

Functions for the historical and projection time steps:

## Usage

``` r
CalcYears(nYear, pYear, CurrentYear, Seasons = 1, Period = NULL)

Years(x, Period = NULL)

Years(x) <- value

nYear(x)

nYear(x) <- value

pYear(x)

pYear(x) <- value

CurrentYear(x)

CurrentYear(x) <- value

Seasons(x)

Seasons(x) <- value
```

## Arguments

- nYear:

  Integer. Number of historical time steps.

- pYear:

  Integer. Number of projection time steps.

- CurrentYear:

  Integer. Final historical year (or index if `CurrentYear < 1900`).

- Seasons:

  Integer. Number of seasons per year. Default `1` (annual).

- Period:

  Character or `NULL`. Controls which time steps are returned. See
  Details.

- x:

  An [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object, or a
  list of such objects. `Years()`, `nYear()`, `CurrentYear()`, and
  `Seasons()` also accept a
  [data](https://msetool.openmse.com/reference/data-class.md) object or
  a list of them.

- value:

  The value to assign: a numeric vector of years for `Years<-`, or a
  single number for the other replacement functions.

## Value

- `CalcYears()` and `Years()` return a numeric vector of time step
  values, or for `Years()` applied to a list, a list of such vectors.

- `nYear()`, `pYear()`, `CurrentYear()`, and `Seasons()` return the
  value of the slot of an
  [om](https://msetool.openmse.com/reference/om-class.md) object, or of
  the embedded `OM` of a
  [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- For a [data](https://msetool.openmse.com/reference/data-class.md)
  object, `nYear()` returns the number of historical years up to
  `YearLH`, `CurrentYear()` returns `YearLH`, and `Seasons()` returns
  the `Seasons` slot. For a list of
  [data](https://msetool.openmse.com/reference/data-class.md) objects
  they return a single value when it is the same for every object, and
  otherwise a list. `pYear()` gives an error for
  [data](https://msetool.openmse.com/reference/data-class.md) objects;
  see
  [`ProjectionYear()`](https://msetool.openmse.com/reference/DataHelpers.md).

- Replacement functions return `x` with the slot updated. `nYear`,
  `pYear`, `CurrentYear`, and `Seasons` can only be replaced in
  [om](https://msetool.openmse.com/reference/om-class.md) objects.

## Details

- `CalcYears()` generates a numeric vector of time step values from
  explicit parameters.

- `Years()` extracts time step values from an
  [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object, or a
  list of such objects, by delegating to `CalcYears()`. For other
  objects with a `Years` slot (e.g.
  [data](https://msetool.openmse.com/reference/data-class.md),
  [pm](https://msetool.openmse.com/reference/pm-class.md), and the
  observation components) it returns that slot.

- `nYear()`, `pYear()`, `CurrentYear()`, and `Seasons()` access and
  replace the number of historical and projection years, the final
  historical year, and the number of seasons per year.

The historical period spans `nYear` time steps ending at `CurrentYear`.
The projection period spans `pYear` time steps beginning after
`CurrentYear`. If `pYear = 0` or `Period = "H"`, only historical values
are returned.

For sub-annual seasons (`Seasons > 1`), time steps are expressed as
decimal dates (e.g. `2020.5` for mid-2020) using
[`lubridate::decimal_date()`](https://lubridate.tidyverse.org/reference/decimal_date.html).
Supported resolutions are half-year, quarter, month, week, and day, as
determined by
[`CalcTSUnits()`](https://msetool.openmse.com/reference/CalcTSUnits.md).

When `CurrentYear < 1900`, a non-calendar index is used and years are
counted backwards from `CurrentYear` rather than mapped to real calendar
years.

`Period` accepts partial matches to `"Historical"` or `"Projection"`
(e.g. `"H"`, `"Hist"`, `"Proj"`). Matching is case-insensitive. `NULL`
(default) returns all time steps.

## See also

[`CalcTSUnits()`](https://msetool.openmse.com/reference/CalcTSUnits.md),
[om](https://msetool.openmse.com/reference/om-class.md)

openMSE Technical Manual: [Simulation
Dimensions](https://docs.openmse.com/tech-populate-om.html#sec-tech-dimensions)

## Examples

``` r
# Annual time steps
CalcYears(nYear=20, pYear=10, CurrentYear=2026)
#>  [1] 2007 2008 2009 2010 2011 2012 2013 2014 2015 2016 2017 2018 2019 2020 2021
#> [16] 2022 2023 2024 2025 2026 2027 2028 2029 2030 2031 2032 2033 2034 2035 2036

# Semi-annual time steps
CalcYears(nYear=20, pYear=10, CurrentYear=2026, Seasons=2)
#>  [1] 2007.000 2007.496 2008.000 2008.497 2009.000 2009.496 2010.000 2010.496
#>  [9] 2011.000 2011.496 2012.000 2012.497 2013.000 2013.496 2014.000 2014.496
#> [17] 2015.000 2015.496 2016.000 2016.497 2017.000 2017.496 2018.000 2018.496
#> [25] 2019.000 2019.496 2020.000 2020.497 2021.000 2021.496 2022.000 2022.496
#> [33] 2023.000 2023.496 2024.000 2024.497 2025.000 2025.496 2026.000 2026.496
#> [41] 2027.000 2027.496 2028.000 2028.497 2029.000 2029.496 2030.000 2030.496
#> [49] 2031.000 2031.496 2032.000 2032.497 2033.000 2033.496 2034.000 2034.496
#> [57] 2035.000 2035.496 2036.000 2036.497

# Historical period only
CalcYears(nYear=20, pYear=10, CurrentYear=2026, Period="H")
#>  [1] 2007 2008 2009 2010 2011 2012 2013 2014 2015 2016 2017 2018 2019 2020 2021
#> [16] 2022 2023 2024 2025 2026
```
