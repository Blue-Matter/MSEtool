# Figures of an `IndexRate()`/`IndexTarget()` Calculation

Figures of an
[`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md)/[`IndexTarget()`](https://msetool.openmse.com/reference/IndexMPs.md)
Calculation

## Usage

``` r
.PlotIndexMP(Calc, MPName, Data)
```

## Arguments

- Calc:

  List returned by
  [`.IndexMPCalc()`](https://msetool.openmse.com/reference/dot-IndexMPCalc.md).

- MPName:

  Name used in the console heading.

- Data:

  The [data](https://msetool.openmse.com/reference/data-class.md) object
  passed to the MP.

## Value

A named list of `ggplot` objects (`Index`, `HCR`, `Catch`), with the
calculation steps (character vector) in its `Steps` attribute and a
one-line summary in its `Heading` attribute.
