# Figures of a `SurplusProduction()` Calculation

Figures of a
[`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md)
Calculation

## Usage

``` r
.PlotSPMP(Advice, Env, Data)
```

## Arguments

- Advice:

  The [advice](https://msetool.openmse.com/reference/advice-class.md)
  object returned by the MP.

- Env:

  The evaluation environment of the MP call.

- Data:

  The [data](https://msetool.openmse.com/reference/data-class.md) object
  passed to the MP.

## Value

A named list of `ggplot` objects (`Index`, `Biomass`, `HCR`, `Catch`;
`Index` and `Catch` when the advice is set by `OnFail`), with the
calculation steps (character vector) in its `Steps` attribute and a
one-line summary in its `Heading` attribute.
