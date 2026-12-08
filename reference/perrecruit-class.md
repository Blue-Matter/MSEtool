# The `perrecruit` S4 Class

An S4 class storing per-recruit quantities evaluated across a vector of
apical fishing mortality values. Produced internally by
[`CalcPerRecruit()`](https://msetool.openmse.com/reference/CalcPerRecruit.md)
during reference point and equilibrium calculations.

## Details

### Spawning numbers-per-recruit

When `SpawnTimeFrac > 0` for any stock, `NPRF_SP` differs from `NPRF`:
survival to the spawn date is computed as \$\$N \cdot \exp(-Z \cdot
\texttt{SpawnTimeFrac})\$\$ so that `SPR`, `SBiomass`, and `SProduction`
reflect abundance at the time of spawning rather than at the start of
the year. When `SpawnTimeFrac = 0` for all stocks, `NPRF_SP` is not
populated.

### SPFrom

When stocks share a spawning component (e.g. a complex), the `SPFrom`
slot of each stock's
[`SRR()`](https://msetool.openmse.com/reference/SRR.md) determines which
stock's (or weighted blend of stocks') `SPRF`/`SPR0` is used when
computing relative `SPR`. This is handled upstream in
[`CalcPerRecruit()`](https://msetool.openmse.com/reference/CalcPerRecruit.md)
before the `SPRF` and `SPR0` slots are populated.

### Relationships between slots

\$\$\texttt{SPR} = \texttt{SPRF} / \texttt{SPR0}\$\$
\$\$\texttt{SBiomass} = \sum_a \texttt{NPRF\\SP}\_a \cdot W_a \cdot
m_a\$\$ \$\$\texttt{SProduction} = \sum_a \texttt{NPRF\\SP}\_a \cdot
f_a\$\$ where \\W_a\\, \\m_a\\, and \\f_a\\ are weight, maturity, and
fecundity at age respectively.

## Slots

- `apicalF`:

  Numeric vector of apical fishing mortality values at which per-recruit
  quantities were evaluated. Length `nF`.

- `NPR0`:

  Numbers-per-recruit at unfished conditions. Array (`Sim × Age × Year`)
  or a list by stock.

- `NPR0_SP`:

  Spawning numbers-per-recruit at unfished conditions, accounting for
  `SpawnTimeFrac`. Array (`Sim × Age × Year`) or a list by stock. Equal
  to `NPR0` when `SpawnTimeFrac` is zero for all stocks.

- `NPRF`:

  Numbers-per-recruit at fishing mortality. Array
  (`Sim × Age × Year × F`) or a list by stock, where the `F` dimension
  has length `nF`.

- `NPRF_SP`:

  Spawning numbers-per-recruit at fishing mortality, accounting for
  `SpawnTimeFrac`. Array (`Sim × Age × Year × F`) or a list by stock.
  Populated only when `SpawnTimeFrac > 0` for any stock; otherwise
  `NULL`.

- `SPR0`:

  Spawning-per-recruit at unfished conditions. Array
  (`Sim × Stock × Year`).

- `SPRF`:

  Spawning-per-recruit at fishing mortality. Array
  (`Sim × Stock × Year × F`).

- `SPR`:

  Spawning-per-recruit relative to unfished, i.e. `SPRF / SPR0`. Array
  (`Sim × Stock × Year × F`).

- `Biomass`:

  Total biomass-per-recruit. Array (`Sim × Stock × Year × F`).

- `SBiomass`:

  Spawning biomass-per-recruit. Array (`Sim × Stock × Year × F`).

- `SProduction`:

  Spawning production-per-recruit, computed from fecundity-at-age rather
  than weight × maturity. Array (`Sim × Stock × Year × F`).

- `Removals`:

  Total removals-per-recruit (landings + dead discards), summed over
  fleets. Array (`Sim × Stock × Year × F`).

- `Landings`:

  Landings-per-recruit, summed over fleets. Array
  (`Sim × Stock × Year × F`).

- `Misc`:

  List reserved for internal use.

## See also

[`CalcPerRecruit()`](https://msetool.openmse.com/reference/CalcPerRecruit.md)

openMSE Technical Manual: [Per-Recruit
Framework](https://docs.openmse.com/tech-reference-points.html#sec-tech-refpoints-perrecruit)
