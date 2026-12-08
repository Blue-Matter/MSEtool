# Length at 50% Maturity Used by Legacy Relative Selectivity

Returns the per-simulation length at 50% maturity that legacy `OM`
objects multiply relative selectivity and retention parameters by.
Called internally by
[`.UpdateSelRet()`](https://msetool.openmse.com/reference/dot-UpdateSelRet.md).

## Usage

``` r
.LegacyL50(Stock, nSim)
```

## Arguments

- Stock:

  A populated
  [stock](https://msetool.openmse.com/reference/stock-class.md) object.

- nSim:

  Integer. Number of simulations.

## Value

A `Sim x Year` array, constant over years. Uses the legacy L50 stored by
the maturity conversion, otherwise `Maturity@Pars$L50`, otherwise the
length at which maturity-at-age reaches 0.5 in the last historical year.

## See also

[`.UpdateSelRet()`](https://msetool.openmse.com/reference/dot-UpdateSelRet.md),
[`ConvertOM()`](https://msetool.openmse.com/reference/ConvertOM.md)
