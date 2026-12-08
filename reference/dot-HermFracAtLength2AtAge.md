# Convert a Herm `FracAtLength` Curve to `Frac` at Age

Passes `FracAtLength` through the age-length key of the `From` stock,
using the same at-length to at-age conversion as the other at-length
schedules (e.g. `Maturity@MeanAtLength`).

## Usage

``` r
.HermFracAtLength2AtAge(Herm, Stock, Years)
```

## Arguments

- Herm:

  A
  [stocktransition](https://msetool.openmse.com/reference/stocktransition-class.md)
  object with `FracAtLength` set.

- Stock:

  The populated `From`
  [stock](https://msetool.openmse.com/reference/stock-class.md) object.

- Years:

  Numeric vector of model years.

## Value

A `[Sim, Age, Year]` array of the fraction remaining in `From` by age,
values in `[0, 1]`.
