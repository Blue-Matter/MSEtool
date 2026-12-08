# Calculate Equilibrium Unfished Number-at-Age

Calculates the equilibrium unfished number-at-age

## Usage

``` r
CalcUnfishedNumber(OM, SP = FALSE, Years = NULL)
```

## Arguments

- OM:

  An [`OM()`](https://msetool.openmse.com/reference/OM.md) object

- SP:

  Logical. Account for `SpawnTimeFrac`? Accounts for spawning timing
  within a time step to calculate the number-at-age at the time of
  spawning

- Years:

  Numeric vector of years (time steps) to calculate. `NULL` (default)
  uses the historical years. For seasonal models, all time steps of each
  calendar year must be included.

## Value

A named list of length
[`nStock()`](https://msetool.openmse.com/reference/Dimensions.md) with
each element an array with dimensions Sim, Age, and Year

## Details

Equilibrium N-at-Age is calculated from `R0` (which may vary over time)
but does NOT account for expected recruitment from the stock-recruit
relationship.

Any changes in `R0` due to time-varying biology (Fecundity-at-Age
changes over time) should be accounted for in `R0`.

## See also

openMSE Technical Manual: [Unfished
Number-at-Age](https://docs.openmse.com/tech-unfished.html#sec-tech-unfished-number)
