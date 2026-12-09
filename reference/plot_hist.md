# Plot Historical and Projected Dynamics

Plotting functions for
[hist](https://msetool.openmse.com/reference/hist-class.md) and
[mse](https://msetool.openmse.com/reference/mse-class.md) objects,
summarizing simulated numbers, biomass, spawning biomass, spawning
production, fishing mortality, vulnerable biomass, landings, discards,
interactions, removals, and effort over time.

## Usage

``` r
PlotNumber(
  object,
  byStock = NULL,
  probs = c(0.05, 0.95),
  nsim = 0,
  Years = NULL,
  free_y = NULL,
  IncHist = TRUE,
  byMP = FALSE,
  Season = NULL,
  units = TRUE,
  Stocks = NULL
)

PlotRecruits(
  object,
  byStock = NULL,
  probs = c(0.05, 0.95),
  nsim = 0,
  Years = NULL,
  free_y = NULL,
  IncHist = TRUE,
  byMP = FALSE,
  AggregateYear = FALSE,
  units = TRUE,
  Stocks = NULL
)

PlotBiomass(
  object,
  byStock = NULL,
  probs = c(0.05, 0.95),
  nsim = 0,
  Years = NULL,
  free_y = NULL,
  IncHist = TRUE,
  byMP = FALSE,
  relative = c("none", "B0", "BMSY"),
  type = c("Equilibrium", "Dynamic"),
  Season = NULL,
  units = TRUE,
  Stocks = NULL
)

PlotSBiomass(
  object,
  byStock = NULL,
  byFemale = TRUE,
  probs = c(0.05, 0.95),
  nsim = 0,
  Years = NULL,
  free_y = NULL,
  IncHist = TRUE,
  byMP = FALSE,
  relative = c("none", "B0", "BMSY"),
  type = c("Equilibrium", "Dynamic"),
  Season = NULL,
  units = TRUE,
  Stocks = NULL
)

PlotSProduction(
  object,
  byStock = NULL,
  byFemale = TRUE,
  probs = c(0.05, 0.95),
  nsim = 0,
  Years = NULL,
  free_y = NULL,
  IncHist = TRUE,
  byMP = FALSE,
  relative = c("none", "B0", "BMSY"),
  type = c("Equilibrium", "Dynamic"),
  Season = NULL,
  units = TRUE,
  Stocks = NULL
)

PlotF(
  object,
  what = c("FDead", "FInteract", "FRetain"),
  byStock = FALSE,
  byFleet = NULL,
  probs = c(0.05, 0.95),
  nsim = 0,
  Years = NULL,
  free_y = NULL,
  IncHist = TRUE,
  byMP = FALSE,
  relative = c("none", "FMSY"),
  Season = NULL,
  Stocks = NULL
)

PlotVBiomass(
  object,
  byStock = NULL,
  byFleet = NULL,
  probs = c(0.05, 0.95),
  nsim = 0,
  Years = NULL,
  free_y = NULL,
  IncHist = TRUE,
  byMP = FALSE,
  VBType = c("Removals", "Landings"),
  Season = NULL,
  units = TRUE,
  Stocks = NULL
)

PlotLandings(
  object,
  byStock = NULL,
  byFleet = NULL,
  probs = c(0.05, 0.95),
  nsim = 0,
  Years = NULL,
  free_y = NULL,
  IncHist = TRUE,
  byMP = FALSE,
  AggregateYear = NULL,
  units = TRUE,
  Stocks = NULL,
  IncCV = TRUE
)

PlotDiscards(
  object,
  byStock = NULL,
  byFleet = NULL,
  probs = c(0.05, 0.95),
  nsim = 0,
  Years = NULL,
  free_y = NULL,
  IncHist = TRUE,
  byMP = FALSE,
  AggregateYear = NULL,
  units = TRUE,
  Stocks = NULL,
  IncCV = TRUE
)

PlotInteractions(
  object,
  byStock = NULL,
  byFleet = NULL,
  probs = c(0.05, 0.95),
  nsim = 0,
  Years = NULL,
  free_y = NULL,
  IncHist = TRUE,
  byMP = FALSE,
  AggregateYear = NULL,
  Stocks = NULL
)

PlotRemovals(
  object,
  byStock = NULL,
  byFleet = NULL,
  probs = c(0.05, 0.95),
  nsim = 0,
  Years = NULL,
  free_y = NULL,
  IncHist = TRUE,
  byMP = FALSE,
  AggregateYear = NULL,
  units = TRUE,
  Stocks = NULL,
  IncCV = TRUE
)

PlotCatch(
  object,
  byStock = NULL,
  byFleet = NULL,
  probs = c(0.05, 0.95),
  nsim = 0,
  Years = NULL,
  free_y = NULL,
  IncHist = TRUE,
  byMP = FALSE,
  AggregateYear = NULL,
  units = TRUE,
  Stocks = NULL,
  IncCV = TRUE
)

PlotDynamics(
  object,
  byStock = NULL,
  byFleet = FALSE,
  byFemale = TRUE,
  byMP = FALSE,
  probs = c(0.05, 0.95),
  nsim = 0,
  Years = NULL,
  free_y = NULL,
  IncHist = TRUE,
  relative = c("none", "B0", "BMSY"),
  type = c("Equilibrium", "Dynamic"),
  Season = NULL,
  AggregateYear = FALSE,
  units = TRUE,
  Stocks = NULL
)
```

## Arguments

- object:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.
  `PlotLandings()`, `PlotDiscards()`, `PlotRemovals()`, and
  [`PlotEffort()`](https://msetool.openmse.com/reference/PlotEffort.md)
  also accept a
  [data](https://msetool.openmse.com/reference/data-class.md) object
  (e.g. `Hist@Data[[1]][[1]]`) or a list of them (see
  [plot_data](https://msetool.openmse.com/reference/plot_data.md)), in
  which case the observed timeseries (no ribbon) is plotted, with
  `byFleet`, `byStock`, and `AggregateYear` applied as described in
  [plot_data](https://msetool.openmse.com/reference/plot_data.md); other
  arguments (`probs`, `nsim`, `Years`, `free_y`, `IncHist`, `byMP`) have
  no effect in that case. For `PlotRemovals()`, the `data`-class series
  is `Landings + Discards` summed together.

- byStock:

  One of `NULL`, `FALSE`, `TRUE`, or `'sum'`. `FALSE` draws each stock
  as its own colored line on a single panel. `TRUE` facets by stock.
  `'sum'` sums across stocks into a single line; for relative time
  series (`relative != 'none'`, see `relative`) the numerator and
  denominator are summed across stocks separately before dividing,
  giving an aggregate ratio (e.g. overall depletion). With `FALSE` and
  more than one MP, MPs are faceted, since stock uses the color channel.
  `NULL` (default) is `'sum'` for an
  [mse](https://msetool.openmse.com/reference/mse-class.md) object with
  more than one stock, so each MP is a colored line, and `FALSE`
  otherwise. `PlotF()` defaults to `FALSE`.

- probs:

  Numeric vector of length 2. Lower and upper quantiles of the shaded
  ribbon across simulations. Default `c(0.05, 0.95)`.

- nsim:

  Integer. Number of individual simulation replicates to overlay as thin
  lines, in addition to the median/ribbon. Default `0` (none).

- Years:

  Optional numeric vector. Subset the time series to these years before
  plotting.

- free_y:

  Logical. When faceting by stock and/or fleet, let each panel's y-axis
  scale independently. Default (`NULL`) is `TRUE`, except for
  `PlotBiomass()`/`PlotSBiomass()`/`PlotSProduction()` with
  `relative != "none"`, where it defaults to `FALSE` (ratios are already
  on a comparable scale across stocks).

- IncHist:

  Logical. For [mse](https://msetool.openmse.com/reference/mse-class.md)
  objects, include the historical period? `FALSE` is a shortcut for
  subsetting `Years` to the projection period only, while still starting
  each MP's line from the last historical value. Default `TRUE`. No
  effect for [hist](https://msetool.openmse.com/reference/hist-class.md)
  objects.

- byMP:

  Logical. For [mse](https://msetool.openmse.com/reference/mse-class.md)
  objects with more than one MP, facet by MP instead of coloring by MP.
  Only takes effect when `byStock` and `byFleet` are not *both* already
  faceting (i.e. there is a free facet dimension); otherwise MP falls
  back to color. Default `FALSE`.

- Season:

  Integer. For seasonal models (`OM@Seasons > 1`), restrict
  `PlotNumber()`/`PlotBiomass()`/`PlotSBiomass()`/`PlotSProduction()`/
  `PlotF()`/`PlotVBiomass()` to a single season (1 = the first timestep
  of each year), giving one snapshot per year instead of the full
  sub-annual sawtooth. These are point-in-time quantities, so no season
  should be summed/averaged to get an annual value the way
  [`Landings()`](https://msetool.openmse.com/reference/catch_timeseries.md)/[`Discards()`](https://msetool.openmse.com/reference/catch_timeseries.md)
  can. Default `NULL` (no filtering). Ignored for non-seasonal models.

- units:

  For
  [`PlotEffort()`](https://msetool.openmse.com/reference/PlotEffort.md):
  character or `NULL`. One of `"Effort"` (the raw effort index),
  `"Trips"` (`Effort x TripsScalar`), or `"Anglers"`
  (`Effort x TripsScalar x AnglerPerTrip`); `TripsScalar`/
  `AnglerPerTrip` are read from the first stock's `Fleet` object for
  each fleet (see
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md)). `NULL`
  (default) auto-selects, per fleet, the most specific unit with the
  required data. When `byFleet = TRUE`, each fleet's facet uses its own
  resolved unit (labelled in the facet strip if they differ); otherwise
  the weakest unit available across all plotted fleets is used for all
  of them, since a raw index and real trip counts can't share one axis
  or line.

  For `PlotNumber()`, `PlotBiomass()`, `PlotSBiomass()`,
  `PlotSProduction()`, `PlotVBiomass()`, `PlotLandings()`,
  `PlotDiscards()`, and `PlotRemovals()`: logical or a character unit
  string. `TRUE` (default) labels the y-axis with the unit implied by
  the stock's own `Units` slots – e.g. a `Weight@Units` of `"kg"`
  combined with an `SRR@Units` of `1000` (R0 in thousands of fish)
  labels `Biomass` in `"t"`, since the raw values are already
  `Number() x WeightAtAge`. `PlotNumber()` instead shows the `SRR@Units`
  scaling alone (e.g. `"Number (thousands)"`). The label is only added
  when the relevant `Units` are set and agree across every plotted
  stock; otherwise it's silently omitted. `FALSE` suppresses the unit
  label entirely (e.g. when a model's `Units` slots aren't set
  correctly). A character string (mass unit for all of these except
  `PlotNumber()`, e.g. `"kg"`, `"t"`, `"lb"`) both relabels the axis
  *and* rescales the plotted values into that unit; requesting a unit
  the stored units can't be converted to (e.g. a target when
  `Weight@Units` is unset, or an unrecognized string) is an error.
  Ignored (`relative` ratios are already unitless) when
  `PlotBiomass()`/`PlotSBiomass()`/ `PlotSProduction()` are called with
  `relative != "none"`.

- Stocks:

  Character or numeric vector. Restrict the plot to specific stocks,
  either by name (matching
  [`StockNames()`](https://msetool.openmse.com/reference/Names.md)) or
  by index. Default `NULL` (all stocks). `byStock` and, for
  `PlotSBiomass()`/ `PlotSProduction()`, the automatic `byFemale` stock
  selection (see Details) are evaluated against this selection rather
  than the full set of stocks in `object` – e.g. `Stocks = "Female"`
  with `byStock = FALSE` plots that one stock's series under its own
  name, without needing `byFemale` to guess at it; providing `Stocks`
  explicitly always disables the automatic `byFemale` complex-matching
  logic (`byStock = 'sum'` then sums exactly the stocks selected,
  instead of guessing the female one).

- AggregateYear:

  Logical. For seasonal models, sum
  `PlotLandings()`/`PlotDiscards()`/`PlotInteractions()`/
  `PlotRemovals()`/[`PlotEffort()`](https://msetool.openmse.com/reference/PlotEffort.md)
  sub-annual values into whole-year totals. Default `NULL` (treated as
  `FALSE`) plots every seasonal time step for
  [hist](https://msetool.openmse.com/reference/hist-class.md)/[mse](https://msetool.openmse.com/reference/mse-class.md)
  objects. For a seasonal
  [data](https://msetool.openmse.com/reference/data-class.md) object,
  `NULL` instead aggregates to calendar years and prints a note on
  plotting by season; see
  [plot_data](https://msetool.openmse.com/reference/plot_data.md).
  Ignored for non-seasonal models.

- relative:

  Character. For `PlotBiomass()`, `PlotSBiomass()`, and
  `PlotSProduction()`: plot absolute values (`"none"`, default), or
  relative to unfished (`"B0"`, via
  [`B_B0()`](https://msetool.openmse.com/reference/relative_ref.md)/[`SB_SB0()`](https://msetool.openmse.com/reference/relative_ref.md)/[`SP_SP0()`](https://msetool.openmse.com/reference/relative_ref.md))
  or to the MSY reference point (`"BMSY"`, via
  [`B_BMSY()`](https://msetool.openmse.com/reference/relative_ref.md)/[`SB_SBMSY()`](https://msetool.openmse.com/reference/relative_ref.md)/[`SP_SPMSY()`](https://msetool.openmse.com/reference/relative_ref.md)).
  For `PlotF()`: `"none"` (default, apical `what` fishing mortality) or
  `"FMSY"` (via
  [`F_FMSY()`](https://msetool.openmse.com/reference/relative_ref.md)).
  See `byStock` above for how `byStock = 'sum'` aggregates a relative
  time series across stocks.

- type:

  Character. One of `"Equilibrium"` or `"Dynamic"`. Which unfished
  baseline to use when `relative = "B0"`; see
  [`B_B0()`](https://msetool.openmse.com/reference/relative_ref.md).
  Ignored otherwise.

- byFemale:

  Logical. See Details. Only applies to
  `PlotSBiomass()`/`PlotSProduction()`.

- what:

  Character. For `PlotF()`, which fishing mortality series to plot:
  `"FDead"` (default, mortality of fish killed), `"FInteract"`
  (mortality of all fish encountered), or `"FRetain"` (mortality of fish
  retained). See
  [`FDead()`](https://msetool.openmse.com/reference/F_timeseries.md)/[`FInteract()`](https://msetool.openmse.com/reference/F_timeseries.md)/[`FRetain()`](https://msetool.openmse.com/reference/F_timeseries.md).
  Apical (max-over-age) fishing mortality is plotted. Ignored when
  `relative = 'FMSY'`, which is always based on `FDead`.

- byFleet:

  Logical. Facet by fleet? Default (`NULL`) facets automatically when
  `object` has more than one fleet, except in
  `PlotDynamics()`/[`plot()`](https://rdrr.io/r/graphics/plot.default.html)
  where it defaults to `FALSE`. Only applies to
  `PlotF()`/`PlotLandings()`/`PlotDiscards()`/`PlotInteractions()`/
  `PlotRemovals()`/[`PlotEffort()`](https://msetool.openmse.com/reference/PlotEffort.md).
  Ignored by `PlotF()` when `relative = 'FMSY'` (always summed over
  fleets). When `object` is a
  [data](https://msetool.openmse.com/reference/data-class.md) object,
  `byFleet` instead follows the three-state `NULL`/`TRUE`/`FALSE`
  behavior described in
  [plot_data](https://msetool.openmse.com/reference/plot_data.md)
  (default `NULL` colors by fleet rather than auto-faceting).

- VBType:

  Character. For `PlotVBiomass()`, `"Removals"` (default, weights
  biomass by fish that die from the encounter, landed or discarded) or
  `"Landings"` (weights by landed fish only); see
  [`VBiomass()`](https://msetool.openmse.com/reference/bio_timeseries.md).

- IncCV:

  Logical. For a
  [data](https://msetool.openmse.com/reference/data-class.md) `object`
  only, draw a shaded band showing the observation uncertainty from the
  slot's `CV`; see
  [plot_data](https://msetool.openmse.com/reference/plot_data.md).
  Default `TRUE`. Ignored for
  [hist](https://msetool.openmse.com/reference/hist-class.md)/[mse](https://msetool.openmse.com/reference/mse-class.md)
  objects.

## Value

A `ggplot` object (a `patchwork` object for `PlotDynamics()`).

## Details

Each function extracts the relevant time series with the corresponding
accessor ([`Number()`](https://msetool.openmse.com/reference/Number.md),
[`Biomass()`](https://msetool.openmse.com/reference/bio_timeseries.md),
[`SBiomass()`](https://msetool.openmse.com/reference/bio_timeseries.md),
[`SProduction()`](https://msetool.openmse.com/reference/bio_timeseries.md),
[`FDead()`](https://msetool.openmse.com/reference/F_timeseries.md)/[`FInteract()`](https://msetool.openmse.com/reference/F_timeseries.md)/[`FRetain()`](https://msetool.openmse.com/reference/F_timeseries.md),
[`Landings()`](https://msetool.openmse.com/reference/catch_timeseries.md),
[`Discards()`](https://msetool.openmse.com/reference/catch_timeseries.md),
[`Interactions()`](https://msetool.openmse.com/reference/catch_timeseries.md),
[`Effort()`](https://msetool.openmse.com/reference/Effort.md)),
summarizes across simulations as a median line with a shaded quantile
ribbon, and returns a `ggplot` object. Set `nsim` to overlay that many
individual simulation replicates as thin lines (the background grid is
dropped in this case so the replicates stand out).

`PlotF()` plots apical (max-over-age) fishing mortality; see `what`
above for which of
[`FDead()`](https://msetool.openmse.com/reference/F_timeseries.md)/[`FInteract()`](https://msetool.openmse.com/reference/F_timeseries.md)/[`FRetain()`](https://msetool.openmse.com/reference/F_timeseries.md)
is used, and `relative` for plotting `F/FMSY` instead.

`PlotInteractions()` plots
[`Interactions()`](https://msetool.openmse.com/reference/catch_timeseries.md)
(total fish encountered, before discard mortality is applied), following
the same `byStock`/ `byFleet`/`AggregateYear` behavior as
`PlotLandings()`/`PlotDiscards()`. It does not accept a
[data](https://msetool.openmse.com/reference/data-class.md) object.

`PlotVBiomass()` plots
[`VBiomass()`](https://msetool.openmse.com/reference/bio_timeseries.md)
– biomass weighted by the fraction of it actually exposed to each
fleet's gear; see `VBType` above (it has no `relative` argument of its
own). For the projection period of
[mse](https://msetool.openmse.com/reference/mse-class.md) objects, this
reflects any change to a fleet's selectivity, retention, or discard
mortality made by the MP (see
[`Advice()`](https://msetool.openmse.com/reference/Advice.md)), not just
the OM baseline.

For [mse](https://msetool.openmse.com/reference/mse-class.md) objects,
each MP is drawn in its own color on the same panel by default
(historical years are shown in a fixed neutral grey); set `byMP = TRUE`
to facet by MP instead where there's a free facet dimension (see `byMP`
above). The last historical year is duplicated into each MP's projection
series so the line continues without a visual gap at the
historical/projection boundary.

`PlotRemovals()` draws
[`Landings()`](https://msetool.openmse.com/reference/catch_timeseries.md)
and
[`Discards()`](https://msetool.openmse.com/reference/catch_timeseries.md)
together on the same panel(s) (see
[`Removals()`](https://msetool.openmse.com/reference/catch_timeseries.md)
for the summed total): for
[hist](https://msetool.openmse.com/reference/hist-class.md) objects they
are distinguished by color; for
[mse](https://msetool.openmse.com/reference/mse-class.md) objects color
is used for MP and linetype distinguishes Landings (solid) from Discards
(dashed). If
[`Discards()`](https://msetool.openmse.com/reference/catch_timeseries.md)
is all zero (or essentially so) across the plotted selection, the
Discards series is dropped and only Landings is shown. For
[data](https://msetool.openmse.com/reference/data-class.md) objects (see
`object` above) they're summed into a single `Landings + Discards`
series instead, since there's no color channel to spare.

See
[`PlotEffort()`](https://msetool.openmse.com/reference/PlotEffort.md)
for fishing effort, documented on its own page. See `units` above for
plotting effort as real trip (or angler) counts instead of the raw
index, where `TripsScalar`/`AnglerPerTrip` are available.

`byStock` and (for `PlotLandings()`/`PlotDiscards()`/`PlotRemovals()`)
`byFleet` control faceting: when both are `TRUE` panels are arranged in
a `Stock x Fleet` grid, matching the behavior of
[`Landings()`](https://msetool.openmse.com/reference/catch_timeseries.md)/[`Discards()`](https://msetool.openmse.com/reference/catch_timeseries.md).
`byFleet = FALSE` sums fleets before plotting. `byStock` has a third
state that `byFleet` doesn't: `byStock = FALSE` colors each stock as its
own line instead of summing (see `byStock` above); `byStock = 'sum'` is
what sums stocks before plotting. When faceting is used, `free_y`
(default `TRUE`) lets each panel's y-axis scale independently, since
stocks or fleets of very different magnitude (e.g. a large and a small
stock) are otherwise hard to compare on a shared scale.

For `PlotSBiomass()` and `PlotSProduction()` with `byStock = 'sum'` and
`byFemale = TRUE`, stocks within the same `OM@Complexes` group are not
naively summed (which would double-count male and female components of
the same population). Instead, within each complex, a stock whose name
matches `"female"` (case-insensitive) is taken as that complex's
contribution to the total. If a complex has more than one stock and no
single stock can be unambiguously identified as female, faceting by
stock is used instead and a message is printed. `byFemale` has no effect
when `byStock = FALSE` (every stock, male and female, is shown colored).

`PlotBiomass()`, `PlotSBiomass()`, `PlotSProduction()`, and `PlotF()`
can plot values relative to unfished or MSY reference points instead of
absolute values; see `relative` and `type` above. For `PlotBiomass()`,
`PlotSBiomass()`, and `PlotSProduction()`, `byStock = 'sum'` with
`relative != 'none'` sums the numerator (e.g. `Biomass`) and denominator
(e.g. `B0`/`BMSY`) across stocks separately before dividing, giving a
true aggregate ratio (e.g. overall depletion).

`PlotDynamics()` arranges `PlotNumber()`, `PlotBiomass()`,
`PlotSBiomass()`, and `PlotRemovals()` into a single, terse figure with
[`patchwork::wrap_plots()`](https://patchwork.data-imaginist.com/reference/wrap_plots.html)
– one panel per row/column of a `2 x 2` grid. Its `byFleet` argument
(and that of [`plot()`](https://rdrr.io/r/graphics/plot.default.html),
which calls it) defaults to `FALSE`. Each argument is forwarded to the
panels that accept it.

`PlotRecruits()` plots
[`Recruits()`](https://msetool.openmse.com/reference/Recruits.md), the
number of fish entering the youngest age class; `AggregateYear = TRUE`
sums them over the seasons of each calendar year. `PlotCatch()` is the
same as `PlotRemovals()`.

## See also

[`Number()`](https://msetool.openmse.com/reference/Number.md),
[`Biomass()`](https://msetool.openmse.com/reference/bio_timeseries.md),
[`SBiomass()`](https://msetool.openmse.com/reference/bio_timeseries.md),
[`SProduction()`](https://msetool.openmse.com/reference/bio_timeseries.md),
[`FDead()`](https://msetool.openmse.com/reference/F_timeseries.md),
[`FInteract()`](https://msetool.openmse.com/reference/F_timeseries.md),
[`FRetain()`](https://msetool.openmse.com/reference/F_timeseries.md),
[`VBiomass()`](https://msetool.openmse.com/reference/bio_timeseries.md),
[`Landings()`](https://msetool.openmse.com/reference/catch_timeseries.md),
[`Discards()`](https://msetool.openmse.com/reference/catch_timeseries.md),
[`Interactions()`](https://msetool.openmse.com/reference/catch_timeseries.md),
[`Removals()`](https://msetool.openmse.com/reference/catch_timeseries.md),
[`Effort()`](https://msetool.openmse.com/reference/Effort.md),
[`B_B0()`](https://msetool.openmse.com/reference/relative_ref.md),
[`B_BMSY()`](https://msetool.openmse.com/reference/relative_ref.md),
[`F_FMSY()`](https://msetool.openmse.com/reference/relative_ref.md)

openMSE Technical Manual: [An Example
MSE](https://docs.openmse.com/start-example-mse.html)

## Examples

``` r
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [709ms]
#> ✔ Initialized hist object [508ms]
#> ✔ Calculated equilibrium unfished conditions [516ms]
#> ✔ Calculated dynamic unfished conditions [29ms]
#> ✔ Optimized catchability (q) for final depletion [60ms]
#> ✔ Calculated MSY reference points [110ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [600ms]
#> ✔ Generated historical data [47ms]
#> ✔ `Simulate()` completed [2.8s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
PlotBiomass(Hist)

PlotF(Hist, relative = 'FMSY')

PlotDynamics(Hist)


# \donttest{
MSE <- Project(Hist, c('CurrentEffort', 'CurrentCatch'))
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 2 MPs ───────────────
#> ✔ Prepared projections [120ms]
#> ✔ [1/2] CurrentEffort [1.2s]
#> ✔ [2/2] CurrentCatch [1.6s]
#> ✔ `Project()` completed [3.0s]
#> ! 2 warnings, 1 assumption recorded. Use `Log(mse)` to view.
PlotBiomass(MSE, byMP = TRUE)

PlotF(MSE, relative = 'FMSY')

PlotDynamics(MSE)

# }

if (FALSE) { # \dontrun{
MHist <- Simulate(MultiStockOM)
PlotSBiomass(MHist, byStock = TRUE)
PlotLandings(MHist, byStock = TRUE, byFleet = TRUE)

# restrict to specific stocks, by name or index
PlotSBiomass(MHist, Stocks = 'Example Butterfish Stock')
} # }
```
