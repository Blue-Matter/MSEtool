# Check and validate seasonal TAC allocation for a `hist` object

Validates the `SeasonalAllocation` slot in the operating model (OM) of a
`hist` object. If unspecified, derives it from `HistoricalWeight`,
blending the historical seasonal removals pattern with the population
biomass seasonal pattern. Returns the updated `hist` object with
fully-specified, validated `HistoricalWeight` and `SeasonalAllocation`
lists.

## Usage

``` r
.CheckSeasonalAllocation(Hist)
```

## Arguments

- Hist:

  A `hist` object containing operating model data.

## Value

The input `hist` object with `hist@OM@HistoricalWeight` and
`hist@OM@SeasonalAllocation` populated and validated for all complexes.

For each complex, `SeasonalAllocation` is resolved in this order:

1.  Use `OM@SeasonalAllocation` if specified.

2.  Derive from
    `OM@HistoricalWeight[f]*historical_share[s,f] + (1-OM@HistoricalWeight[f])*abundance_share[s]`,
    pooled over the last `OM@Control$SeasonalAllocationYears` years
    (default 5).
