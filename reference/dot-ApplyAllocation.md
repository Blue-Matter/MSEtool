# Split a Stock-Wide TAC Across Fleets by a Fixed Allocation

Split a Stock-Wide TAC Across Fleets by a Fixed Allocation

## Usage

``` r
.ApplyAllocation(TAC, Allocation, Data)
```

## Arguments

- TAC:

  Single numeric TAC value.

- Allocation:

  `NULL`, or a positive numeric vector of length `nFleet`; see
  [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md).

- Data:

  A [data](https://msetool.openmse.com/reference/data-class.md) object,
  used to determine `nFleet`.

## Value

`TAC` unchanged if `Allocation` is `NULL`, otherwise a numeric vector of
length `nFleet`.
