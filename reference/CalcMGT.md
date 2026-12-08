# Mean Generation Time

Calculates the mean generation time (MGT), defined as the mean age of a
mature female in the population at unfished equilibrium under natural
mortality only. MGT is used as the time unit for the \\B\_\text{Low}\\
reference point calculation.

## Usage

``` r
CalcMGT(OM, Years = NULL, silent = FALSE)
```

## Arguments

- OM:

  An [om](https://msetool.openmse.com/reference/om-class.md) or
  [hist](https://msetool.openmse.com/reference/hist-class.md) object.

- Years:

  Numeric; calendar year(s) at which MGT is evaluated. If `NULL`
  (default), the final historical year is used. For seasonal models,
  specify integer calendar years; all seasons within each year are used
  automatically.

- silent:

  Logical. If `TRUE`, suppresses progress messages. Default `FALSE`.

## Value

An array with dimensions `[Sim, Stock, Year]` containing MGT in years.
Dimensions where values are identical across simulations or years are
collapsed by
[`ReduceDims()`](https://msetool.openmse.com/reference/ReduceDims.md).
Like [`CalcSPR0()`](https://msetool.openmse.com/reference/CalcSPR0.md)
and [`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md),
`CalcMGT()` does not itself store the result – assign it to
`Hist@Reference@MGT` if needed.

## Details

MGT is computed as:

\$\$\text{MGT} = \frac{\sum_a a \cdot l_a \cdot m_a}{\sum_a l_a \cdot
m_a}\$\$

where \\l_a\\ is survivorship to age \\a\\ under natural mortality only
(with \\l_1 = 1\\) and \\m_a\\ is maturity-at-age. In seasonal models
age classes are in decimal-year units (e.g. 0.25, 0.5, ...) and \\M_a\\
is the per-season instantaneous rate, so the formula gives MGT in years
consistent with an equivalent annual model.

Parameters are taken from the last season of each requested calendar
year. If M or maturity vary by year, MGT will vary correspondingly.

## See also

[`CalcSPR0()`](https://msetool.openmse.com/reference/CalcSPR0.md),
[reference](https://msetool.openmse.com/reference/reference-class.md)

openMSE Technical Manual: [Reference
Points](https://docs.openmse.com/concept-ref-points.html), [Mean
Generation
Time](https://docs.openmse.com/tech-reference-points.html#sec-tech-refpoints-mgt)
