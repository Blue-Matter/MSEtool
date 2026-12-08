# Fished equilibrium initial conditions

For stocks with `Depletion@Initial` \< 1 and no
`Depletion@Misc$InitialAtAge`, replaces the initial numbers-at-age with
the equilibrium reached under constant fishing, scaled so that the
initial depletion equals `Depletion@Initial`.

## Usage

``` r
.CalcInitialFishedEquilibrium(Hist, silent = FALSE)
```

## Arguments

- Hist:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) object,
  after
  [`.CalcDynamicInitial()`](https://msetool.openmse.com/reference/dot-CalcDynamicInitial.md)
  and `.PrepHistMisc()`.

- silent:

  Logical. Suppress messages?

## Value

The modified [hist](https://msetool.openmse.com/reference/hist-class.md)
object.

## Details

The equilibrium is found by repeating the first year's time steps
through the historical population dynamics until the age structure,
including the plus group and the spatial distribution, no longer
changes. Recruitment follows the stock-recruit relationship without
deviations. Fishing uses the biology, selectivity, retention, discard
mortality, fleet `Effort x Efficiency`, and seasonal effort pattern of
the first historical year (or `Misc$InitYear`). When no fleet has effort
in that year, the effort and efficiency of the first year with effort
are used. A common multiplier on this fishing pattern, stored in
`Depletion@Misc$InitialEffortScale`, is solved for each simulation and
stock so that the initial biomass (or spawning biomass) after applying
`SRR@RecDevInit` and the first `SRR@RecDevHist` equals
`Depletion@Initial` times the unfished equilibrium in the same time
step.

Stocks without `Depletion@Initial` are not fished while the equilibrium
is calculated and keep their unfished initial conditions.
