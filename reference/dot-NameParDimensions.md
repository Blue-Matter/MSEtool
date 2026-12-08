# Assign Dimension Names to an Unnamed Parameter Array

Assigns `Sim`, `Year`, and optionally `Area` dimension names to `Par` if
it does not already have them. Aborts if the `Year` dimension length is
greater than 1 but not equal to `length(Years)`.

## Usage

``` r
.NameParDimensions(Par, nSim = NULL, Years = NULL, nArea = NULL)
```

## Arguments

- Par:

  An array with 2 or 3 dimensions and no existing `dimnames`.

- nSim:

  Integer. Total number of simulations, used to label the `Sim`
  dimension.

- Years:

  Numeric vector of year labels.

- nArea:

  Integer or `NULL`. If non-`NULL`, used to label the `Area` dimension.

## Value

`Par` with `dimnames` assigned.
