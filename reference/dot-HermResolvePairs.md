# Resolve `om@Herm` Pairs to Stock Indices and Broadcast Hazard Arrays

Resolve `om@Herm` Pairs to Stock Indices and Broadcast Hazard Arrays

## Usage

``` r
.HermResolvePairs(OM, Years)
```

## Arguments

- OM:

  An [om](https://msetool.openmse.com/reference/om-class.md) object.

- Years:

  Numeric vector of years the hazard arrays must cover.

## Value

A list with `From`, `To` (integer vectors, one per pair, 1-based stock
index) and `Hazard` (list of `[sim, age, year]` arrays, one per pair).
All empty if `OM@Herm` is `NULL`/empty.
