# Generate Historical Fishery Data

Internal wrapper function to generate historical fishery data for all
simulation replicates in an operating model history object.

## Usage

``` r
.GenerateHistoricalData(Hist, parallel = FALSE, silent = FALSE)
```

## Arguments

- Hist:

  `Hist` object populated with historical fishery dynamics

- parallel:

  Logical; if `TRUE`, generates data across simulations in parallel
  using a `future` plan established by
  [`SetupParallel()`](https://msetool.openmse.com/reference/SetupParallel.md).
  Default `FALSE`.

- silent:

  Logical; if `TRUE`, suppress progress bars and status messages

## Value

Updated `Hist` object with `Hist@Data` containing simulated historical
data

## Details

Iterates over simulation replicates, generating life history,
exploitation, effort, landings, discards, CPUE, and survey data for each
stock or stock complex. If all simulation replicates produce identical
data, only the first replicate is returned.
