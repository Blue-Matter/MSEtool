# Initial depletion of a numbers-at-age array

Biomass (`Reference = "B0"`) or spawning biomass (`"SB0"`) of `NAtAge`
relative to the unfished equilibrium in the same time step. Spawning
biomass uses the numbers surviving natural mortality to the time of
spawning.

## Usage

``` r
.InitialDepletionRatio(Hist, st, NAtAge, InitYear)
```

## Arguments

- Hist:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) object.

- st:

  Integer stock index.

- NAtAge:

  Numbers-at-age, `Sim x Age x Area`.

- InitYear:

  Time-step index.

## Value

Numeric vector of length `nSim`.
