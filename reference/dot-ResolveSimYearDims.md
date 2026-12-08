# Resolve Consistent Sim and Year Dimensions

Determines the union of simulation indices and years across two arrays,
then extends both to match. Used by
[`.AtSize2AtAge()`](https://msetool.openmse.com/reference/dot-AtSize2AtAge.md)
to align `MeanAtSize` and the Age-Size Key before the conversion loop.

## Usage

``` r
.ResolveSimYearDims(MeanAtSize, ASK)
```

## Arguments

- MeanAtSize:

  Numeric array with a `Sim` dimension name.

- ASK:

  Age-Size Key array with `Sim` and `Year` dimension names.

## Value

A named list:

- `MeanAtSize`: extended array.

- `ASK`: extended array.

- `nSim`: resolved integer number of simulations.

- `sims`: integer vector of simulation indices.

- `Years`: sorted numeric vector of the year union.
