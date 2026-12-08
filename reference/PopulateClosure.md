# Populate a Closure Object

Populates a `Closure` array for a fleet, ensuring proper dimensions
across simulations, years, and spatial areas.

## Usage

``` r
PopulateClosure(Closure, nArea, nSim = 5, Years, silent = FALSE)
```

## Arguments

- Closure:

  An array representing fleet-specific area closures, or `NULL.`

- nArea:

  Integer. Number of spatial areas.

- nSim:

  Integer. Number of simulation replicates.

- Years:

  Numeric vector of model years.

- silent:

  Logical; if `TRUE`, suppresses informational messages.

## Value

An array representing fleet area closures with proper dimensions and
dimnames.

## Details

`PopulateClosure()` ensures the Closure array has dimensions: sim × year
× area. If the array is empty, it defaults to 1 (open) for all areas.

Existing arrays are checked for compatibility with `nArea`. Dimension
names for `Sim`, `Year`, and `Area` are automatically added if missing.

## Examples

``` r
Closure <- NULL
Closure_pop <- PopulateClosure(Closure, nArea = 5, nSim = 3, Years = 2000:2025)
```
