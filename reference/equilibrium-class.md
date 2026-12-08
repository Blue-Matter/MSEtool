# The `equilibrium` S4 Class

An S4 class storing absolute-scale equilibrium quantities evaluated
across a vector of apical fishing mortality values, accounting for the
stock-recruitment relationship. Produced by
[`CalcEquilibrium()`](https://msetool.openmse.com/reference/CalcEquilibrium.md).

## Details

### Scaling from per-recruit to absolute

All F-dependent slots are obtained by multiplying the corresponding
per-recruit quantity from a
[perrecruit](https://msetool.openmse.com/reference/perrecruit-class.md)
object by equilibrium recruitment: \$\$\texttt{Recruits}\_{s,F} =
R\_{0,s} \cdot \phi(\texttt{SPR}\_{s,F})\$\$ where \\\phi\\ is the
relative recruitment function from the stock's
[`SRR()`](https://msetool.openmse.com/reference/SRR.md) and \\R\_{0,s}\\
is unfished recruitment. Values of `RelRecruits` below zero are floored
at zero before scaling.

### Complexes

When stocks belong to the same complex they share a single apical F, and
`SPR` for each stock is computed relative to that complex-level F. The
`RelRecruits` scaling is still applied per stock.

## Slots

- `apicalF`:

  Numeric vector of apical fishing mortality values at which equilibrium
  quantities were evaluated. Length `nF`.

- `SPR0`:

  Spawning-per-recruit at unfished conditions. Array
  (`Sim × Stock × Year`).

- `SPR`:

  Spawning-per-recruit relative to unfished, i.e. `SPRF / SPR0`. Array
  (`Sim × Stock × Year × F`).

- `RelRecruits`:

  Relative recruitment from the stock-recruitment relationship,
  evaluated at each `SPR` value. Array (`Sim × Stock × Year × F`).

- `Recruits`:

  Absolute equilibrium recruitment (`R0 × RelRecruits`). Array
  (`Sim × Stock × Year × F`).

- `Number`:

  Absolute equilibrium numbers-at-age (`NPRF × Recruits`), summed over
  the age dimension. Array (`Sim × Stock × Year × F`).

- `Biomass`:

  Absolute equilibrium total biomass. Array (`Sim × Stock × Year × F`).

- `SBiomass`:

  Absolute equilibrium spawning biomass. Array
  (`Sim × Stock × Year × F`).

- `SProduction`:

  Absolute equilibrium spawning production, computed from
  fecundity-at-age rather than weight × maturity. Array
  (`Sim × Stock × Year × F`).

- `Removals`:

  Absolute equilibrium total removals (landings + dead discards), summed
  over fleets. Array (`Sim × Stock × Year × F`).

- `Landings`:

  Absolute equilibrium landings, summed over fleets. Array
  (`Sim × Stock × Year × F`).

- `Misc`:

  List reserved for internal use.

## See also

[`CalcEquilibrium()`](https://msetool.openmse.com/reference/CalcEquilibrium.md),
[perrecruit](https://msetool.openmse.com/reference/perrecruit-class.md)

openMSE Technical Manual: [Equilibrium
Recruitment](https://docs.openmse.com/tech-reference-points.html#sec-tech-refpoints-rec)
