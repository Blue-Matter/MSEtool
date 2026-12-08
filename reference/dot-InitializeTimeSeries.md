# Initialize Time Series Slots

Internal helper used to initialize time-series slots in a historical or
projection object based on an
[`OM()`](https://msetool.openmse.com/reference/OM.md) specification.

## Usage

``` r
.InitializeTimeSeries(Hist, Period = c("Historical", "Projection"), MPs = NULL)
```

## Arguments

- Hist:

  A history/projection object containing an `OM` slot.

- Period:

  Character string indicating the time period. Either `"Historical"` or
  `"Projection"`.

- MPs:

  Optional vector of management procedure names. Required when
  `Period = "Projection"`.

## Value

The modified `Hist` object with initialized time-series slots.

## Details

This function allocates and populates arrays for numbers, biomass,
fishing mortality, landings, discards, effort, and spatial distribution
for either the `"Historical"` or `"Projection"` period.
