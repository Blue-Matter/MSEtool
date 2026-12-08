# Structure a CV-at-Age Value into a Standard Array

Convenience wrapper around
[`.Structure()`](https://msetool.openmse.com/reference/dot-Structure.md)
for CV-at-age values. Handles three input forms:

## Usage

``` r
.StructureCV(CVatAge, nSim)
```

## Arguments

- CVatAge:

  Scalar, length-2 bounds vector, or array of CV-at-age values.

- nSim:

  Integer. Number of simulations. Only used when `CVatAge` is a length-2
  bounds vector.

## Value

An array with dimensions `nSim × nage × nTS`.

## Details

- Scalar: passed directly to
  [`.Structure()`](https://msetool.openmse.com/reference/dot-Structure.md).

- Length-2 vector: treated as uniform bounds, first converted via
  [`.StructurePar()`](https://msetool.openmse.com/reference/dot-StructurePar.md)
  before structuring.

- Array or longer vector: passed directly to
  [`.Structure()`](https://msetool.openmse.com/reference/dot-Structure.md).
