# Seasonal allocation of annual effort advice

Derives, for each complex, the seasonal shares used to split annual
effort advice across the seasons of each year: each fleet's historical
effort in each season, pooled over the last
`OM@Control$SeasonalAllocationYears` historical years (default 5), as a
fraction of its total effort over those years. Fleets with no effort in
that window are split evenly.

## Usage

``` r
.SeasonalEffortAllocation(Hist)
```

## Arguments

- Hist:

  A `hist` object.

## Value

Named list (one element per complex) of `nSim` x `Seasons` x `nFleet`
arrays, each `[sim, , fleet]` slice summing to 1.
