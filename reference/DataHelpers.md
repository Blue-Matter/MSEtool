# Data Helper Functions

A collection of helper functions for extracting key values from a `Data`
object, including TAC advice, and year indices for historical and
projection time steps.

## Usage

``` r
LastTAC(Data, TACType = c("Removals", "Landings"))

LastHistYearInd(Data)

ProjectionYear(Data)

SeasonOfYear(x, Seasons = NULL, Year = NULL)
```

## Arguments

- Data:

  An object of class [data](https://rdrr.io/r/utils/data.html).

- TACType:

  Character. Catch returned when no TAC has been set: `'Removals'`
  (default; landings plus discards) or `'Landings'`.

- x:

  A [data](https://rdrr.io/r/utils/data.html) object, or a numeric
  vector of years.

- Seasons:

  Integer. Seasons per year. Required when `x` is not a `data` object;
  ignored otherwise.

- Year:

  Numeric. The year to query. Defaults to the most recent year in the
  resolved years vector.

## Value

- `LastTAC()`: A numeric scalar giving the last TAC, or the most recent
  annual catch of type `TACType` if no TAC is available.

&nbsp;

- `LastHistYearInd()`: An integer giving the index of the last
  historical year in `Data@Years`.

&nbsp;

- `ProjectionYear()`: A positive integer giving the current projection
  year index.

&nbsp;

- `SeasonOfYear()`: A list with elements `Seasons` (the number of
  seasons) and `SeasonInd` (the season index, `1..Seasons`, of `Year`).

## Functions

- `LastTAC()`: Get the last TAC (Total Allowable Catch) from the advice
  slot. If no TAC has been set, returns the catch of type `TACType`
  (summed over fleets, ignoring `NA`) in the most recent year; for
  seasonal data (`Seasons > 1`), the most recent complete calendar year
  (see
  [`AnnualData()`](https://msetool.openmse.com/reference/AnnualData.md)).

- `LastHistYearInd()`: Get the index of the last historical year within
  `Data@Years`. This is the position of the final year that does not
  exceed `Data@YearLH`, and is typically used to subset or index time
  series vectors aligned to `Data@Years`.

- `ProjectionYear()`: Get the index of the current projection time step
  relative to `Data@YearLH`. Returns `1` in the first projection year,
  incrementing by one each subsequent timestep

- `SeasonOfYear()`: Get the season of a given (or, by default, the
  current/most recent) year. `x` may be a `data` object (`Seasons` is
  then taken from `x@Seasons` and `Year` defaults to the most recent
  element of `x@Years`) or a plain numeric vector of years, in which
  case `Seasons` must be supplied.

## See also

[`DataTrim()`](https://msetool.openmse.com/reference/DataTrim.md)

openMSE Technical Manual: [The Data
Object](https://docs.openmse.com/mp-data-object.html), [Data Passed to
the
MP](https://docs.openmse.com/tech-advice-implementation.html#sec-tech-advice-datayear)
