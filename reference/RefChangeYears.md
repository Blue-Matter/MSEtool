# Years Where Reference Point Inputs Change

Finds the years in which the parameters that determine the equilibrium
unfished values or the MSY reference points change. Between these
change-point years the parameters, and so the reference points, are
constant.

## Usage

``` r
RefChangeYears(
  x,
  Type = c("MSY", "Unfished"),
  Period = c("All", "Historical", "Projection")
)

# S3 method for class 'RefChangeYears'
print(x, ...)
```

## Arguments

- x:

  An [om](https://msetool.openmse.com/reference/om-class.md) or
  [hist](https://msetool.openmse.com/reference/hist-class.md) object. An
  `om` is populated first.

- Type:

  `'MSY'` (default) for the parameters affecting the MSY reference
  points: the stock parameters affecting the unfished values, the
  stock-recruitment parameters, the fleet selectivity, retention,
  discard mortality, and weight-at-age, and the relative fishing
  mortality among fleets (effort x catchability, unless
  `OM@RefEffortYears` is set). `'Unfished'` for the parameters affecting
  the equilibrium unfished values: natural mortality, weight, maturity,
  fecundity, semelparity, `R0`, the unfished spatial distribution, and
  sex change.

- Period:

  Years to search: `'All'` (default; historical and projection),
  `'Historical'`, or `'Projection'`.

- ...:

  Not used.

## Value

A numeric vector of calendar years, always including the first year of
`Period`. Attribute `Parameters` is a named list (by year) of the
parameters that change in each year after the first. The object has
class `RefChangeYears` (attributes `Type` and `Period`), which prints a
summary by parameter; use
[`as.numeric()`](https://rdrr.io/r/base/numeric.html) for a plain
vector.

## Details

By default,
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)
calculates the MSY reference points for the last historical year only
(see `RefYears` in [`OM()`](https://msetool.openmse.com/reference/OM.md)
`Control`), and records an assumption in the log if the parameters
affecting them change over time. Use the years returned by
`RefChangeYears()` to calculate the MSY reference points for every
change-point year, either before simulating:

    OM@Control$RefYears <- RefChangeYears(OM)
    Hist <- Simulate(OM)

or for an existing
[hist](https://msetool.openmse.com/reference/hist-class.md) object:

    Hist@Reference@MSY <- CalcMSY(Hist, Years = RefChangeYears(Hist))

The equilibrium unfished values (`Hist@Unfished@Equilibrium`) are always
calculated for every change-point year (`Type = 'Unfished'`), historical
and projection.

Only changes specified in the operating model are detected. Changes made
during the projection by a management procedure (e.g., to selectivity or
retention) are not.

For seasonal models, a change-point year is a calendar year whose
seasonal values differ from those of the previous year.

## Methods (by generic)

- `print(RefChangeYears)`: Print the change-point years and, for each
  parameter, the years in which it changes.

## See also

[`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md),
[`CalcUnfished_Equilibrium()`](https://msetool.openmse.com/reference/CalcUnfished_Equilibrium.md)
