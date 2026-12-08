# Convert a Single Parameter Value to a Structured Array

Converts one element of a `Pars` list to a named `Sim × Year` (or
`Sim × Year × Area`) array according to the following rules:

## Usage

``` r
.StructurePar(Par, nSim = NULL, Years = NULL, nArea = NULL)
```

## Arguments

- Par:

  A scalar, length-2 bounds vector, numeric vector of length `nSim`, or
  an existing array.

- nSim:

  Integer. Number of simulations.

- Years:

  Numeric vector of year labels for the `Year` dimension.

- nArea:

  Integer or `NULL`. If non-`NULL`, output gains an `Area` dimension.

## Value

A named array with dimensions `Sim × Year` or `Sim × Year × Area`.

## Details

- If already an array, dimension names are assigned via
  [`.NameParDimensions()`](https://msetool.openmse.com/reference/dot-NameParDimensions.md)
  if missing.

- If length 2 (and `nSim != 2`), treated as uniform bounds and sampled
  via [`stats::runif()`](https://rdrr.io/r/stats/Uniform.html), one
  stream per simulation.

- Otherwise, values are recycled or truncated to `nSim` and wrapped in a
  1-year array.
