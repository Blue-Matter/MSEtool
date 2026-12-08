# Check and Standardise Selectivity-at-Age to a Maximum of 1

Checks whether the maximum selectivity-at-age value equals 1 for each
simulation, year, and (optionally) area. Where the maximum is below 0.99
and non-zero, the slice is rescaled so its maximum equals 1. Returns
`MeanAtAge` unchanged if all slices already have a maximum \>= 0.99.

## Usage

``` r
.CheckSelectivityMaximum(object)
```

## Arguments

- object:

  A `Selectivity` object with `MeanAtAge` slot a n umeric array of
  selectivity-at-age values. Dimensions `Sim × Age × Year` or
  `Sim × Age × Year × Area`.

## Value

`MeanAtAge` with each affected slice rescaled so its maximum equals 1,
with original `dimnames` preserved.

## Details

Selectivity-at-age not peaking at 1 means that apical fishing mortality
does not correspond with F-at-age, which can produce unexpected
behaviour in downstream calculations. If `alert = TRUE`, an assumption
is recorded identifying the affected simulations, years, and areas.
