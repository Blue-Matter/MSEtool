# Filter a TAC Recommendation for `data`/`mp`-Style Management Procedures

Replaces negative or non-finite TAC values with `NA`. Intended as a
final robustness check on TAC values proposed inside a management
procedure (see
[`Advice()`](https://msetool.openmse.com/reference/Advice.md)) before
they are returned. Each element of `TAC` (e.g. one per fleet) is checked
independently.

## Usage

``` r
FilterTAC(TAC)
```

## Arguments

- TAC:

  A numeric vector of TAC recommendations (e.g. one value, or one per
  fleet).

## Value

A numeric vector the same length as `TAC`, with negative or non-finite
values replaced by `NA`.

## See also

[`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md),
[`Advice()`](https://msetool.openmse.com/reference/Advice.md)

## Examples

``` r
FilterTAC(c(120, -5, NA, Inf, 340))
#> [1] 120  NA  NA  NA 340
```
