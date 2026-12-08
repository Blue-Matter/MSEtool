# Legacy Maturity-at-Age Schedule

Builds the logistic maturity-at-age model that legacy `OM` objects use:
`L50` and `L95` are converted to ages with the von Bertalanffy growth
parameters of each simulation and year. Called internally by
`.OM2stock()`.

## Usage

``` r
.LegacyMaturityAtAge(Stock)
```

## Arguments

- Stock:

  A populated
  [stock](https://msetool.openmse.com/reference/stock-class.md) object
  with length-based maturity parameters (`L50`, `L50_95`) and von
  Bertalanffy growth parameters.

## Value

A [`Maturity()`](https://msetool.openmse.com/reference/Maturity.md)
object with `Model = MaturityAtAge`, `A50` and `A50_95` as `Sim x Year`
arrays, and the per-simulation `L50` in `Misc$LegacyL50`; or `NULL` if
`Stock` lacks the required parameters.

## See also

[`ConvertOM()`](https://msetool.openmse.com/reference/ConvertOM.md),
[`MaturityAtAge()`](https://msetool.openmse.com/reference/Maturity-Models.md)
