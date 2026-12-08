# Populate Default Size Classes for a Length or Weight Object

If `object@Classes` is empty, calculates a default set of size class
lower bounds spanning from 0 to the maximum expected size. The upper
bound is determined by
[`.CalcMaxBin()`](https://msetool.openmse.com/reference/dot-CalcMaxBin.md)
using the object's mean-at-age, CV-at-age, truncation SD, and
distribution. Returns `object` unchanged if `Classes` is already
populated.

## Usage

``` r
.PopulateClasses(object, MaxBin = NULL)
```

## Arguments

- object:

  A [`Length()`](https://msetool.openmse.com/reference/Length.md) or
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md) object
  with slots `Classes`, `MeanAtAge`, `CVatAge`, `TruncSD`, and `Dist`.

- MaxBin:

  Optional upper bound for the classes (see
  [`.SpecMaxBin()`](https://msetool.openmse.com/reference/dot-SpecMaxBin.md)).
  If `NULL`, it is calculated from `object@MeanAtAge` and
  `object@CVatAge`.

## Value

`object` with `object@Classes` populated if it was previously empty.

## Details

The default class structure uses 39 equal-width bins. `Classes` stores
the lower bound of each bin; the upper bound of each bin is the lower
bound of the next, and the final bin is open-ended (captures all values
above its lower bound).
