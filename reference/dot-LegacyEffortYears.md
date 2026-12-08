# Historical Year Index of Legacy Effort Control Points

Maps legacy `EffYears` to historical year indices the way legacy `OM`
objects do. Called internally by `.OM2Effort()`.

## Usage

``` r
.LegacyEffortYears(EffYears, nYear)
```

## Arguments

- EffYears:

  Numeric vector of legacy effort control points.

- nYear:

  Integer. Number of historical years.

## Value

Integer vector of indices in `1:nYear`.
