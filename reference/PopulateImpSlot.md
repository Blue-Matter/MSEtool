# Populate an ImpSlot Object

Expands `Mean` and `SD` to named `[Sim]` arrays, `Compliance` to a named
`[Sim x Year]` array, and generates a stochastic lognormal `Error` array
from `Mean`/`SD` if not supplied directly. Mirrors
[`PopulateCatchObs()`](https://msetool.openmse.com/reference/PopulateCatchObs.md)'s
`CV`/`Bias`/`Error` handling, applied to `Mean`/`SD` instead. Left
untouched (all slots `NULL`) if the input object is empty – see
[`EmptyObject()`](https://msetool.openmse.com/reference/EmptyObject.md)
– so that the (common) case of an unconfigured implementation model
incurs no extra computation.

## Usage

``` r
PopulateImpSlot(ImpSlot, nSim, Years)
```

## Arguments

- ImpSlot:

  An [impslot](https://msetool.openmse.com/reference/impslot-class.md)
  object.

- nSim:

  Integer. Number of simulation replicates.

- Years:

  Integer vector. Calendar years (historical and projection).

## Value

A populated
[impslot](https://msetool.openmse.com/reference/impslot-class.md)
object.

## Details

`Compliance` is expanded to a `[Sim x Year]` array, using the same
conventions as every other structured OM parameter: a scalar is a fixed
value for every simulation and year; a length-2 vector is
`c(lower, upper)` bounds sampled once per simulation (held constant
across years); a full array is respected as-is, with named `Year`
dimnames treated as breakpoints and forward-filled to cover all of
`Years` (see
[`Extend()`](https://msetool.openmse.com/reference/Extend.md)/[`ExtendYears()`](https://msetool.openmse.com/reference/Extend.md)).

## See also

[`PopulateImp()`](https://msetool.openmse.com/reference/PopulateImp.md),
[impslot](https://msetool.openmse.com/reference/impslot-class.md),
[`ImpSlot()`](https://msetool.openmse.com/reference/ImpSlot.md)
