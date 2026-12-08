# Decay numbers-at-age to an observation point within the time step

An index observed part-way through a time step sees the population after
the mortality accumulated up to that point, so numbers are decayed by
\\\exp(-Z_a \tau)\\. `Timing` is a fraction of the *time step*, so in a
seasonal model it is within-season - the same convention as
`Stock@SpawnTimeFrac`.

## Usage

``` r
.DecayNumbersToTiming(Number, Proj, stocks, x, TSIndex, timing, areas)
```

## Arguments

- Number:

  List (per stock) of numbers, `[Age x Area]` for a single time step or
  `[Age x Year x Area]` for several.

- Proj:

  A `hist`/`Proj` object.

- stocks:

  Integer vector of stock indices matching `Number`.

- x:

  Integer. Simulation index.

- TSIndex:

  Integer vector of time-step indices, matching `Number`.

- timing:

  Numeric. Fraction of the time step, in `[0, 1)`.

- areas:

  Integer vector of area indices to include.

## Value

`Number`, decayed. Returned unchanged when `timing` is `0`, `NA`, or the
mortality needed to decay it is unavailable.

## Details

Applied identically when generating historical and projected indices, so
the two are on the same footing and catchability is not left absorbing a
timing offset across the projection boundary.
