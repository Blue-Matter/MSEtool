# Example Management Procedures

Simple management procedures (MPs) designed for testing and
demonstration. Each MP function accepts a
[data](https://msetool.openmse.com/reference/data-class.md) object and
returns an
[advice](https://msetool.openmse.com/reference/advice-class.md) object.
MPs are assigned `class "mp"` so they are recognised by the MSE
framework.

## Usage

``` r
CurrentEffort(Data)

CurrentCatch(Data)

CurrentLandings(Data)

AverageCatch(Data)

ExampleMPs()
```

## Arguments

- Data:

  A [data](https://msetool.openmse.com/reference/data-class.md) object
  containing historical observations.

## Value

- `CurrentEffort`, `CurrentCatch`, `CurrentLandings`, `AverageCatch`: an
  [advice](https://msetool.openmse.com/reference/advice-class.md)
  object; see
  [`Advice()`](https://msetool.openmse.com/reference/Advice.md) for
  constructor details.

- `ExampleMPs`: a character vector of the example MP names.

## Details

- `CurrentEffort`: Keeps each fleet's fishing effort at its level in the
  last historical year (relative effort 1). Each time step, the effort
  is allocated across areas by the OM's spatial targeting (`Mode` and
  `Targeting` in
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md)), as for
  any effort advice without an area split. Fleets with a historical
  spatial distribution specified in the OM (`Distribution` in
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md)) keep
  their distribution from the last historical year. In a seasonal model,
  each season repeats that season's effort from the last historical
  year - see *Seasonal models* below. The `Data` argument is accepted
  for framework compatibility but is not used.

- `CurrentCatch`: Sets the TAC for each fleet to the removals observed
  in the last historical year, in the same units as `Landings`. Returns
  an empty
  [advice](https://msetool.openmse.com/reference/advice-class.md) object
  if no landings data are available.

- `CurrentLandings`: Sets the TAC for each fleet to the landings
  observed in the last historical year, in the same units as `Landings`.
  Returns an empty
  [advice](https://msetool.openmse.com/reference/advice-class.md) object
  if no landings data are available.

- `AverageCatch`: Sets the TAC to the mean total removals (summed over
  fleets) across all historical years, in the same units as
  `Data@Landings`. Returns an empty
  [advice](https://msetool.openmse.com/reference/advice-class.md) object
  if no landings data are available.

- `ExampleMPs`: Returns a character vector naming all example MPs
  defined in this group, for use in batch testing or MP selection.

### Seasonal models

`CurrentCatch`, `CurrentLandings`, and `AverageCatch` reference a fixed
historical baseline that does not depend on when the MP is called, so
each carries an `EverySeason` attribute of `TRUE`, forcing the framework
to call them at every timestep of the operating model regardless of
`Interval`. In a seasonal model (`Seasons > 1`), each call returns the
value for the season it is advising.

`CurrentEffort` returns an empty
[`Advice()`](https://msetool.openmse.com/reference/Advice.md). When no
`TAC` or `Effort` has been advised for a fleet, its effort in each
season equals its effort in the same season of the last historical year,
so each projection year's Q1 repeats the last historical Q1. An empty
[`Advice()`](https://msetool.openmse.com/reference/Advice.md) returned
after a `TAC` or `Effort` keeps that control in place (see
[`Advice()`](https://msetool.openmse.com/reference/Advice.md)).
`CurrentEffort` also carries the `EverySeason` attribute, although its
advice is the same whichever timestep it is called in.

### Data lag

`CurrentCatch`, `CurrentLandings`, and `AverageCatch` carry a `DataLag`
attribute of `0`, so they always see the complete historical period
regardless of the OM's
[`DataLag()`](https://msetool.openmse.com/reference/DataLag.md), and the
same baseline catch applies from the first projection year onward.
`CurrentEffort` uses the last historical effort directly and is likewise
unaffected by `DataLag`.

## See also

[`Advice()`](https://msetool.openmse.com/reference/Advice.md),
[`CheckCatch()`](https://msetool.openmse.com/reference/CheckCatch.md),
[data](https://msetool.openmse.com/reference/data-class.md),
[advice](https://msetool.openmse.com/reference/advice-class.md)

openMSE Technical Manual: [Example Management
Procedures](https://docs.openmse.com/mp-example-mps.html)

## Examples

``` r
# \donttest{
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [629ms]
#> ✔ Initialized hist object [483ms]
#> ✔ Calculated equilibrium unfished conditions [448ms]
#> ✔ Calculated dynamic unfished conditions [29ms]
#> ✔ Optimized catchability (q) for final depletion [59ms]
#> ✔ Calculated MSY reference points [115ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [495ms]
#> ✔ Generated historical data [43ms]
#> ✔ `Simulate()` completed [2.6s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
Data <- Hist@Data[[1]][[1]]
CurrentEffort(Data)
#> 
#> ── A  `?MSEtool::advice-class()` Object ──
#> 
#> `TAC`: not specified
#> `TACType`: "Removals"
#> `TACUnit`: "Biomass"
#> `Effort`: not specified
#> `EffType`: "Rel"
#> `Closure`: not specified
#> `Selectivity`: not specified
#> `Retention`: not specified
#> `DiscardMortality`: not specified
#> `BagLimit`: not specified
#> `LimitType`: "angler"
#> `ClosureMode`: "discard"
CurrentCatch(Data)
#> 
#> ── A  `?MSEtool::advice-class()` Object ──
#> 
#> `TAC`: 639.6542992
#> `TACType`: "Removals"
#> `TACUnit`: "Biomass"
#> `Effort`: not specified
#> `EffType`: "Rel"
#> `Closure`: not specified
#> `Selectivity`: not specified
#> `Retention`: not specified
#> `DiscardMortality`: not specified
#> `BagLimit`: not specified
#> `LimitType`: "angler"
#> `ClosureMode`: "discard"
AverageCatch(Data)
#> 
#> ── A  `?MSEtool::advice-class()` Object ──
#> 
#> `TAC`: 1704.654642
#> `TACType`: "Removals"
#> `TACUnit`: "Biomass"
#> `Effort`: not specified
#> `EffType`: "Rel"
#> `Closure`: not specified
#> `Selectivity`: not specified
#> `Retention`: not specified
#> `DiscardMortality`: not specified
#> `BagLimit`: not specified
#> `LimitType`: "angler"
#> `ClosureMode`: "discard"
# }

if (FALSE) { # \dontrun{
MSE <- runMSE(SingleStockOM, MPs = ExampleMPs())
} # }


```
