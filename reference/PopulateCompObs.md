# Populate Composition Observation Error

Populate a
[compobs](https://msetool.openmse.com/reference/compobs-class.md) object
by expanding `SampleSize`, `ESS`, `Theta`, and `Shift` across simulation
replicates, years, and composition bins, and applying default values
where slots are unspecified.

## Usage

``` r
PopulateCompObs(
  Comp,
  nSim,
  HistYears,
  ProjYears,
  Bins = NULL,
  BinName = "Class"
)
```

## Arguments

- Comp:

  A [compobs](https://msetool.openmse.com/reference/compobs-class.md)
  object. Used for landed catch-at-age (`Obs@LandingsAtAge`), discarded
  catch-at-age (`Obs@DiscardsAtAge`), landed catch-at-size
  (`Obs@LandingsAtSize`), and discarded catch-at-size
  (`Obs@DiscardsAtSize`).

- nSim:

  Integer. Number of simulation replicates.

- HistYears:

  Integer vector. Calendar years of the historical period.

- ProjYears:

  Integer vector. Calendar years of the projection period.

- Bins:

  Numeric vector. Age classes for age composition slots, or lower bounds
  of the length bins for size composition slots. Used to set the length
  of the `Bin` dimension and to name it in the populated `Shift` array.
  `NULL` is accepted only when
  [`EmptyObject()`](https://msetool.openmse.com/reference/EmptyObject.md)
  returns `TRUE` for `Comp`.

- BinName:

  Character scalar. Name used for the bin dimension in populated arrays,
  typically `"Age"` or `"Class"`.

## Value

A populated
[compobs](https://msetool.openmse.com/reference/compobs-class.md)
object.

## Details

If
[`EmptyObject()`](https://msetool.openmse.com/reference/EmptyObject.md)
returns `TRUE` for `Comp`, or both `SampleSize` and `ESS` are `NULL`,
the object is returned without composition generation settings and no
composition data are generated.

Otherwise the following slots are populated:

**`SampleSize`**: expanded to a named `[nSim x nYear]` array covering
all historical and projection years. A length-2 input `c(lower, upper)`
is interpreted as bounds of a Uniform distribution from which `nSim`
values are drawn. If `NULL`, defaults silently to the populated `ESS`
array.

**`ESS`**: expanded in the same way as `SampleSize`. If `NULL`, defaults
silently to the populated `SampleSize` array.

**`Theta`**: expanded to a named `[nSim x nYear]` array of values in
`(0, 1]`. If `NULL`, defaults silently to 1. A length-2 input is treated
as Uniform bounds.

**`Shift`**: expanded to a named `[nSim x nYear x nBin]` array where
`nBin = length(Bins)`. Accepted input forms:

- `NULL` (default): no shift applied; slot remains `NULL`.

- Scalar: constant offset across all simulations, years, and bins, which
  leaves the composition unchanged.

- Vector of length `nBin`: bin-specific offset, constant across
  simulations and years.

- Named matrix with any subset of `Sim`, `Year`, and `Bin` dimensions
  with change-point years.

- Full `[nSim x nYear x nBin]` array.

When conditioning on real data, `SampleSize`, `ESS`, and `Shift` are set
internally. How the populated slots generate compositions is described
in the Details of
[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md).

## See also

[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md),
[compobs](https://msetool.openmse.com/reference/compobs-class.md),
[`PopulateObs()`](https://msetool.openmse.com/reference/PopulateObs.md),
