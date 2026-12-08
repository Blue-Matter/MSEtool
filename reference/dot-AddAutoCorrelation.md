# Add Auto-Correlation to a Vector of Values

Applies an AR(1) auto-correlation structure to a vector of independent
values, conditioning on a provided last observed value. The
transformation scales each value to preserve the marginal variance under
the AR(1) process.

## Usage

``` r
.AddAutoCorrelation(values, ac, last_value)
```

## Arguments

- values:

  `numeric` vector. Independent values to be transformed with
  auto-correlation (e.g., log recruitment deviations).

- ac:

  `numeric` scalar. Auto-correlation coefficient, typically in \[-1,
  1\].

- last_value:

  `numeric` scalar. The last observed value from the preceding time
  period, used to condition the first element of `values`.

  The AR(1) recursion applied is:

  \$\$x_t = \rho \cdot x\_{t-1} + \epsilon_t \cdot \sqrt{1 - \rho^2}\$\$

  where \\\rho\\ is `ac` and \\\epsilon_t\\ are the input `values`. The
  \\\sqrt{1 - \rho^2}\\ scaling ensures the marginal variance of \\x_t\\
  equals the variance of \\\epsilon_t\\.

## Value

A `numeric` vector of the same length as `values` with AR(1)
auto-correlation applied.

## See also

[`GenMultiStockRecDevs()`](https://msetool.openmse.com/reference/GenMultiStockRecDevs.md)
