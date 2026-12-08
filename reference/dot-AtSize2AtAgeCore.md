# Core At-Size to At-Age Conversion Loop

Internal function called by `.AtSize2AtAge`. Multiplies `MeanAtSize`
through the transpose of the Age-Size Key for each simulation, year, and
optionally area. By the time this is called, `MeanAtSize` and `ASK` are
already extended to consistent `nSim` and `Years` dimensions.

## Usage

``` r
.AtSize2AtAgeCore(
  MeanAtAge,
  MeanAtSize,
  ASK,
  nSim,
  nAge,
  nTS,
  nArea = 1,
  bySim = TRUE,
  byArea = FALSE,
  allow_shortcut = TRUE
)
```

## Arguments

- MeanAtAge:

  Pre-allocated output array initialised to zero. Dimensions:
  `Sim × Age × Year` or `Sim × Age × Year × Area`.

- MeanAtSize:

  Numeric array of mean-at-size values. Dimensions: `Sim × Class × Year`
  or `Sim × Class × Year × Area`.

- ASK:

  Age-Size Key array. Dimensions: `Sim × Age × Class × Year`.

- nSim:

  Integer. Number of simulations.

- nAge:

  Integer. Number of age classes.

- nTS:

  Integer. Number of time steps.

- nArea:

  Integer. Number of areas. Use `1` when `byArea = FALSE`.

- bySim:

  Logical. If `TRUE`, uses a per-simulation ASK slice. If `FALSE`, uses
  slice 1 for all simulations.

- byArea:

  Logical. If `TRUE`, loops over areas using a 4-D `MeanAtSize`. Default
  `FALSE`.

- allow_shortcut:

  Logical. If `TRUE` (default), collapses a fully-saturated (all
  `> 0.99`) at-size slice to a constant `1` at-age value instead of
  computing the ALK-weighted sum

## Value

`MeanAtAge` array with all values filled.
