# The `refpointsMSY` S4 Class

An S4 class storing MSY-based biological reference points. Produced
internally during reference point calculations and not intended to be
modified directly by users.

## Details

### Reference point calculations

MSY reference points are derived from the per-recruit quantities in a
[perrecruit](https://msetool.openmse.com/reference/perrecruit-class.md)
object by identifying the apical fishing mortality that maximises total
removals (or optionally landing), accounting for the stock-recruitment
relationship.

All slots share the same `Sim × Stock × Year` dimensions, where the
`Year` dimension reflects the year(s) for which biological and fishery
parameters were evaluated.

## Slots

- `FMSY`:

  Fishing mortality rate at MSY (`Sim × Stock × Year`).

- `BMSY`:

  Total biomass at MSY (`Sim × Stock × Year`).

- `SBMSY`:

  Spawning biomass at MSY (`Sim × Stock × Year`).

- `SPMSY`:

  Spawning production at MSY (`Sim × Stock × Year`).

- `SPRMSY`:

  Spawning potential ratio at MSY (`Sim × Stock × Year`).

- `MSYLandings`:

  Landed catch at MSY (`Sim × Stock × Year`).

- `MSYDiscards`:

  Dead discards at MSY (`Sim × Stock × Year`).

- `Misc`:

  List reserved for internal use. \#'

## See also

[perrecruit](https://msetool.openmse.com/reference/perrecruit-class.md)

openMSE Technical Manual: [MSY Reference
Points](https://docs.openmse.com/tech-reference-points.html#sec-tech-refpoints-msy)
