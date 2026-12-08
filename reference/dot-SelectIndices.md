# Select and Validate Indices from One or More `indicesdata` Objects

Select and Validate Indices from One or More `indicesdata` Objects

## Usage

``` r
.SelectIndices(Data, IndexSource, Indices)
```

## Arguments

- Data:

  A [data](https://msetool.openmse.com/reference/data-class.md) object.

- IndexSource:

  Character vector of one or both of `'Survey'`, `'CPUE'`; see
  [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md).
  Indices from each requested source are combined column-wise, in the
  order given.

- Indices:

  Character, integer, or `NULL`; see
  [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md).

## Value

A list with elements `Value` and `CV` (`[nYear x nSelected]`; `CV` is
`NA` where unset), and, each of length `nSelected`: `Ref` (`NA` where
unset), `Name`, `Timing` (`0` where unset), `Units` (`NA` where unset),
and `Source`/`Column` (the slot and column each selected index comes
from).
