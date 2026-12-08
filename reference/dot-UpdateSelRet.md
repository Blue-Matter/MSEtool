# Update Selectivity and Retention for Relative Length Parameters

Scales `L5`, `LFS`, `LR5`, and `LFR` parameters by the
length-at-50%-maturity when the legacy OM used relative length
parameters (`OM@isRel == TRUE`). Called internally by
[`ConvertOM()`](https://msetool.openmse.com/reference/ConvertOM.md).

## Usage

``` r
.UpdateSelRet(OM, om)
```

## Arguments

- OM:

  An
  [OM-legacy](https://msetool.openmse.com/reference/OM-legacy-class.md)
  object.

- om:

  An [om](https://msetool.openmse.com/reference/om-class.md) object
  being constructed by
  [`ConvertOM()`](https://msetool.openmse.com/reference/ConvertOM.md).

## Value

The [om](https://msetool.openmse.com/reference/om-class.md) object `om`
with updated selectivity and retention parameters.

## See also

[`ConvertOM()`](https://msetool.openmse.com/reference/ConvertOM.md),
[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md),
[`Retention()`](https://msetool.openmse.com/reference/Retention.md)
