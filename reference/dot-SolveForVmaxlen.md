# Solve for Vmaxlen or Rmaxlen at the Maximum Length Class

Recalculates `Vmaxlen` (selectivity) or `Rmaxlen` (retention) to
correspond to the maximum length bin rather than `Linf`, as was done in
legacy objects. Called internally by
[`ConvertOM()`](https://msetool.openmse.com/reference/ConvertOM.md).

## Usage

``` r
.SolveForVmaxlen(om, type = c("Selectivity", "Retention"))
```

## Arguments

- om:

  An [om](https://msetool.openmse.com/reference/om-class.md) object.

- type:

  Character. One of `"Selectivity"` or `"Retention"`.

## Value

The [om](https://msetool.openmse.com/reference/om-class.md) object with
updated `Vmaxlen` or `Rmaxlen` parameters for all stock-fleet
combinations.

## See also

[`ConvertOM()`](https://msetool.openmse.com/reference/ConvertOM.md),
[`.VmaxLenOpt()`](https://msetool.openmse.com/reference/dot-VmaxLenOpt.md),
[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md),
[`Retention()`](https://msetool.openmse.com/reference/Retention.md)
