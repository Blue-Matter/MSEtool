# Selectivity, Retention, Weight, Fecundity, and Maturity Model Helpers

Low-level curve functions used internally by
[`FecundityModels()`](https://msetool.openmse.com/reference/Fecundity-Models.md),
[`MaturityModels()`](https://msetool.openmse.com/reference/Maturity-Models.md),
[`RetentionModels()`](https://msetool.openmse.com/reference/Retention-Models.md),
[`SelectivityModels()`](https://msetool.openmse.com/reference/Selectivity-Models.md),
and
[`WeightModels()`](https://msetool.openmse.com/reference/Weight-Models.md).

## Usage

``` r
allometric(x, scale, exponent)

dnormal(lens, lfs, sl, sr)

double_normal(x, x5, xF, xMax)

logistic_50_95(x, x50, x50_95, asymp = 1)
```

## Arguments

- x:

  Numeric vector of values (ages, lengths, or weights) at which to
  evaluate the curve.

- scale:

  Multiplicative scale parameter (`allometric`).

- exponent:

  Power exponent (`allometric`).

- lens:

  Numeric vector of lengths (`dnormal`).

- lfs:

  Length at full selection, the peak of the `dnormal` curve.

- sl:

  Standard deviation of the ascending limb of `dnormal`.

- sr:

  Standard deviation of the descending limb of `dnormal`. Use `Inf` for
  a flat-topped (one-sided) curve.

- x5:

  Value of `x` at 5% of the maximum (ascending limb of `double_normal`).

- xF:

  Value of `x` at the peak of the `double_normal` curve.

- xMax:

  Maximum value on the descending limb of `double_normal`, expressed as
  a proportion between 0 and 1.

- x50:

  Value of `x` at 50% of the asymptote (`logistic_50_95`).

- x50_95:

  Interval between the 50% and 95% points (`logistic_50_95`).

- asymp:

  Asymptote of the logistic curve. Defaults to `1`.

## Value

Each function returns a numeric vector of the same length as the primary
input (`x` or `lens`).

## Details

**`allometric(x, scale, exponent)`**

Returns `scale * x ^ exponent`. Suitable for length-weight and
length-fecundity relationships.

**`dnormal(lens, lfs, sl, sr)`**

Double-normal (dome-shaped) selectivity curve evaluated at `lens`. The
ascending limb uses standard deviation `sl` and the descending limb uses
`sr`. Set `sr = Inf` for a flat-topped curve.

\$\$S(l) = 2^{-\left(\frac{l - l\_{fs}}{s}\right)^2}\$\$

where \\s = sl\\ if \\l \le l\_{fs}\\ and \\s = sr\\ otherwise.

**`double_normal(x, x5, xF, xMax)`**

Parameterises and evaluates `dnormal` from three inputs: the 5%
ascending point `x5`, the peak `xF`, and the descending plateau `xMax`.
Returns a flat vector of ones if both `x5` and `xF` are zero.

**`logistic_50_95(x, x50, x50_95, asymp)`**

Standard logistic curve parameterised by the 50% point and the 50-to-95%
interval:

\$\$S(x) = \frac{a}{1 + \exp\\\left(-\frac{\ln 19}{x\_{50,95}}(x -
x\_{50})\right)}\$\$

where \\a\\ is `asymp`.

## See also

[`FecundityModels()`](https://msetool.openmse.com/reference/Fecundity-Models.md),
[`MaturityModels()`](https://msetool.openmse.com/reference/Maturity-Models.md),
[`RetentionModels()`](https://msetool.openmse.com/reference/Retention-Models.md),
[`SelectivityModels()`](https://msetool.openmse.com/reference/Selectivity-Models.md),
[`WeightModels()`](https://msetool.openmse.com/reference/Weight-Models.md)
