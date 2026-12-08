# Estimate a Per-Index Log-Linear Trend Slope

Estimate a Per-Index Log-Linear Trend Slope

## Usage

``` r
.TrendSlope(IndexSmooth, TrendYears)
```

## Arguments

- IndexSmooth:

  `[nSelected x nYear]` matrix of (optionally smoothed) index values.

- TrendYears:

  `NULL` (trend disabled) or a positive integer, `>= 2`; see
  [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md).

## Value

A numeric vector, length `nSelected`, of annual log-scale slopes (`0`
for every index when `TrendYears` is `NULL`, or where an index has fewer
than 2 non-`NA`/positive values in the trend window).
