# Decay full `[Sim x Age x Year x Area]` numbers to an observation point

The all-simulation counterpart of
[`.DecayNumbersToTiming()`](https://msetool.openmse.com/reference/dot-DecayNumbersToTiming.md),
used when conditioning observation error where every simulation is
handled at once. Mortality differs by simulation, so \\Z\\ is built per
simulation.

## Usage

``` r
.DecayNumberListToTiming(Number, Hist, stocks, timing)
```

## Arguments

- Number:

  List (per stock) of `[Sim x Age x Year x Area]` arrays.

- Hist:

  A `hist` object.

- stocks:

  Integer vector of stock indices matching `Number`.

- timing:

  Numeric. Fraction of the time step, in `[0, 1)`.

## Value

`Number`, decayed, or unchanged when `timing` is `0`/`NA` or the
mortality is unavailable.
