# Calculate Reference Yield

Internal function to calculate reference yields in terms of either
`Landings` and/or `Removals`.

## Usage

``` r
.CalcRefYield(
  Hist,
  type = c("Landings", "Removals"),
  Units = c("Biomass", "Number"),
  parallel = FALSE,
  silent = FALSE
)
```

## Arguments

- Hist:

  `hist` class object containing historical fishery dynamics

- type:

  Character vector; one or both of `Landings` and `Removals`

- Units:

  Character; either `Biomass` or `Number`

- parallel:

  Logical; if `TRUE`, optimizes reference yield across simulations in
  parallel using a `future` plan established by
  [`SetupParallel()`](https://msetool.openmse.com/reference/SetupParallel.md).
  Default `FALSE`.

- silent:

  Logical; if `TRUE`, suppress progress bars

## Value

Updated `Hist` object with reference yields stored in
`Hist@Reference$RefLandings` and/or `Hist@Reference$RefRemovals`

## Details

Reference yield is calculated as the highest yield (in units of `Units`)
summed across all fleets for a given fixed F policy over the entire
projection period.
