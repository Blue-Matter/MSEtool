# Structure and Extend a `Pars` List

Each element is converted to a named `Sim × Year` (or
`Sim × Year × Area`) array via
[`.StructurePar()`](https://msetool.openmse.com/reference/dot-StructurePar.md),
a random walk is applied to any parameter paired with an `*SD` entry
(unless `nArea` is supplied), and all arrays are extended to consistent
dimensions via
[`.ExtendPars()`](https://msetool.openmse.com/reference/dot-ExtendPars.md).

## Usage

``` r
.StructurePars(Pars, nSim = NULL, Years = NULL, nArea = NULL)
```

## Arguments

- Pars:

  Named list of parameter values. Each element may be a scalar, a
  length-2 uniform bounds vector, an `nSim`-length vector, or an
  existing array. See
  [`.StructurePar()`](https://msetool.openmse.com/reference/dot-StructurePar.md)
  for full conversion rules.

- nSim:

  Integer. Number of simulations. Required unless all elements of `Pars`
  are already arrays.

- Years:

  Numeric vector of years used to label the `Year` dimension.

- nArea:

  Integer or `NULL`. Number of spatial areas. If non-`NULL`, arrays gain
  a third `Area` dimension and random walks are suppressed.

## Value

A named list of arrays, each with dimensions `Sim × Year` or
`Sim × Year × Area`, with consistent extents across all elements.
