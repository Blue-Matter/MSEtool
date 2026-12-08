# Average the Most Recent Years of an Index Matrix into a Status Vector

Average the Most Recent Years of an Index Matrix into a Status Vector

## Usage

``` r
.RecentStatus(IndexSmooth, RecentYears)
```

## Arguments

- IndexSmooth:

  `[nSelected x nYear]` matrix of (optionally smoothed) index values.

- RecentYears:

  Positive integer; see
  [`IndexRate()`](https://msetool.openmse.com/reference/IndexMPs.md).

## Value

A numeric vector, length `nSelected`.
