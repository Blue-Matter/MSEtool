# Plot Observed Fishery Data

Plotting functions for the observed (or simulated, with observation
error) fishery data in
[data](https://msetool.openmse.com/reference/data-class.md) objects. A
[data](https://msetool.openmse.com/reference/data-class.md) object holds
one realization of the data for one stock complex, so these functions
draw a single line per fleet or index.

## Usage

``` r
PlotCPUE(
  object,
  byFleet = NULL,
  Season = NULL,
  units = TRUE,
  AggregateYear = NULL,
  IncCV = TRUE,
  Sim = NULL,
  Complex = NULL,
  byStock = FALSE
)

PlotSurvey(
  object,
  byFleet = NULL,
  Season = NULL,
  units = TRUE,
  AggregateYear = NULL,
  IncCV = TRUE,
  Sim = NULL,
  Complex = NULL,
  byStock = FALSE
)

PlotData(
  object,
  byFleet = NULL,
  AggregateYear = NULL,
  Season = NULL,
  units = TRUE,
  showDiscards = FALSE,
  IncCV = TRUE,
  IncComp = TRUE,
  Sim = NULL,
  Complex = NULL,
  byStock = FALSE
)

# S4 method for class 'data,ANY'
plot(x, y, ...)
```

## Arguments

- object:

  A [data](https://msetool.openmse.com/reference/data-class.md),
  [om](https://msetool.openmse.com/reference/om-class.md), or
  [hist](https://msetool.openmse.com/reference/hist-class.md) object, or
  a list of [data](https://msetool.openmse.com/reference/data-class.md)
  objects. See Details.

- byFleet:

  Logical. Controls how multiple fleets (or indices) are displayed.
  Default (`NULL`) draws every fleet as its own colored line in a single
  panel. `TRUE` facets by fleet instead (one panel per fleet). `FALSE`
  sums across fleets and draws a single total line, for
  `Landings`/`Discards`/`Effort` only: `CPUE` and `Survey` indices have
  different scales and units and are never summed, so `FALSE` draws them
  the same as `NULL`. No effect when the slot has only one fleet. In
  `PlotData()`, a fleet or index keeps the same color in every panel.

- Season:

  For seasonal data (`object@Seasons > 1`), the season(s) (1 = the first
  timestep of each year) used for `CPUE`/`Survey`. When aggregating (see
  `AggregateYear`), the annual index is the mean over these seasons;
  with `AggregateYear = FALSE`, only time steps in these seasons are
  plotted. One of:

  - `NULL` (default): all seasons.

  - An integer vector, applied to every index.

  - For `PlotData()`, a list with elements `CPUE` and/or `Survey`, each
    an integer vector for every index in that slot, or a list with one
    element per index (in index order, or named by index; `NULL` for all
    seasons), e.g. `list(Survey = list(Spring = 2, Autumn = 4))`. For
    `PlotCPUE()`/`PlotSurvey()`, the per-index list is given directly,
    e.g. `list(Spring = 2, Autumn = 4)`.

  An index observed in only one season always uses that season, unless a
  season was set for that index specifically: it can't be averaged over
  other seasons, and a `Season` meant for the other indices shouldn't
  blank it. A message lists any index left with no observations in its
  selected season(s). Ignored for non-seasonal data and by
  [`PlotLandings()`](https://msetool.openmse.com/reference/plot_hist.md)/[`PlotDiscards()`](https://msetool.openmse.com/reference/plot_hist.md)/[`PlotRemovals()`](https://msetool.openmse.com/reference/plot_hist.md)/[`PlotEffort()`](https://msetool.openmse.com/reference/PlotEffort.md),
  which are always summed when aggregated.

- units:

  Logical or a character unit string. `TRUE` (default) labels the y-axis
  with the slot's own `Units` (e.g. `object@CPUE@Units`, `"kg/trip"`)
  when it's set. `FALSE` suppresses the unit label. For
  [`PlotLandings()`](https://msetool.openmse.com/reference/plot_hist.md)/[`PlotDiscards()`](https://msetool.openmse.com/reference/plot_hist.md)
  only, `object@Landings@Units`/ `object@Discards@Units` is a mass unit,
  so a character string (`"kg"`, `"t"`, `"lb"`, etc.) both relabels the
  axis *and* rescales the plotted values into that unit; requesting a
  character unit for `PlotCPUE()`/ `PlotSurvey()` is an error, since
  those `Units` (e.g. `"kg/trip"`) aren't in a recognized conversion
  table. No effect on
  [`PlotEffort()`](https://msetool.openmse.com/reference/PlotEffort.md),
  which has no unit concept for a single `data-class` object.

- AggregateYear:

  Logical or `NULL`. For seasonal data (`object@Seasons > 1`), whether
  to aggregate to calendar years with
  [`AnnualData()`](https://msetool.openmse.com/reference/AnnualData.md)
  before plotting: `Landings`, `Discards`, and `Effort` are summed over
  the seasons of each year, and `CPUE`/`Survey` are averaged over the
  seasons in `Season` (all seasons by default). Incomplete calendar
  years (e.g. a partially observed final year) are dropped, so a partial
  year isn't read as a low annual total. `NULL` (default) aggregates and
  prints a note on how to plot by season instead; `TRUE` aggregates
  without the note; `FALSE` plots every seasonal time step. Ignored for
  non-seasonal data.

- IncCV:

  Logical. Draw the observation uncertainty from the slot's `CV` as a
  shaded band (see Details)? Default `TRUE`.

- Sim:

  Integer, or `NULL` (default: the first). The simulation to plot when
  `object` holds data for more than one simulation.

- Complex:

  Integer or character, or `NULL` (default: the first). The complex (by
  position or name) to plot when `object` holds data for more than one
  complex.

- byStock:

  One of `FALSE` (default), `TRUE`, or `'sum'`. For a slot holding a
  list of objects named by the complex and/or its stocks (see
  [data](https://msetool.openmse.com/reference/data-class.md)), `FALSE`
  draws each element as its own line colored by stock (or complex), with
  a panel per fleet or index; `TRUE` facets by stock and colors by
  fleet; `'sum'` combines the elements into one series per fleet or
  index. No effect on a slot holding one object.

- showDiscards:

  Logical. `PlotData()` only. By default (`FALSE`), the `Discards` panel
  is omitted when it's populated but every value (across
  sims/years/fleets) is zero. Set `TRUE` to always show it.

- IncComp:

  Logical. `PlotData()` only. Add bubble plots of the populated
  composition slots below the timeseries panels? Default `TRUE`.

- x:

  A [data](https://msetool.openmse.com/reference/data-class.md) object.

- y:

  Unused.

- ...:

  Additional arguments passed to `PlotData()`.

## Value

A `ggplot` object (a `patchwork` object for `PlotData()`), or `NULL`
invisibly if the relevant slot isn't populated.

## Details

`object` can be a
[data](https://msetool.openmse.com/reference/data-class.md) object, an
[om](https://msetool.openmse.com/reference/om-class.md) object (its
`Data` slot, one
[data](https://msetool.openmse.com/reference/data-class.md) object per
complex), a [hist](https://msetool.openmse.com/reference/hist-class.md)
object (its simulated `Data`, one
[data](https://msetool.openmse.com/reference/data-class.md) object per
simulation and complex), or a list of
[data](https://msetool.openmse.com/reference/data-class.md) objects
named by complex, or a list of such lists (one per simulation). When
more than one simulation or complex is available, the first is plotted,
with a message; select another with `Sim` and `Complex`.

Fleets and indices with no non-zero values are not drawn.

`PlotCPUE()` and `PlotSurvey()` plot the `CPUE` and `Survey` slots
respectively.
[`PlotLandings()`](https://msetool.openmse.com/reference/plot_hist.md),
[`PlotDiscards()`](https://msetool.openmse.com/reference/plot_hist.md),
[`PlotRemovals()`](https://msetool.openmse.com/reference/plot_hist.md),
and
[`PlotEffort()`](https://msetool.openmse.com/reference/PlotEffort.md)
(see [plot_hist](https://msetool.openmse.com/reference/plot_hist.md))
also accept a
[data](https://msetool.openmse.com/reference/data-class.md) object and
are documented here for that case.

If the relevant slot is not populated (`NULL`, e.g. no survey configured
for this OM), the function prints an informational message and returns
`NULL` invisibly rather than plotting an empty panel.
[`PlotRemovals()`](https://msetool.openmse.com/reference/plot_hist.md)
plots `Landings` `+` `Discards`; it's omitted (with the same message)
only when *both* are unpopulated, and silently treats either as `0` when
just one is populated.

For seasonal data (`object@Seasons > 1`), every function aggregates to
calendar years by default (catch and effort summed, indices averaged;
see `AggregateYear`) and prints a note pointing to
`AggregateYear = FALSE` and `Season` for plotting by season.

Each timeseries panel shows the observation uncertainty from the slot's
`CV` (when populated and positive) as a shaded lognormal 95% interval,
`Value * exp(+/- 1.96 * sqrt(log(1 + CV^2)))`, or as an error bar for an
isolated observation. When fleets are summed (`byFleet = FALSE`), and
for
[`PlotRemovals()`](https://msetool.openmse.com/reference/plot_hist.md),
the CV of the total assumes independent errors. Set `IncCV = FALSE` to
omit it.

`PlotData()` arranges whichever of `Landings`, `Discards`, `Effort`,
`CPUE`, and `Survey` are populated into a single figure with
[`patchwork::wrap_plots()`](https://patchwork.data-imaginist.com/reference/wrap_plots.html),
silently omitting panels for slots that aren't, without a message for
missing slots. Below them (with `IncComp = TRUE`, the default), it adds
a bubble plot for each populated composition slot (`LandingsAtAge`,
`DiscardsAtAge`, `LandingsAtSize`, `DiscardsAtSize`, `SurveyAtAge`,
`SurveyAtSize`; see
[plot_comp](https://msetool.openmse.com/reference/plot_comp.md)),
omitting any whose values are all zero or missing. With
`byFleet = FALSE`, size compositions whose fleets use different
size-class grids are shown by fleet instead of summed, with a message.
Fleet color legends are collected into a single shared legend
(`patchwork::plot_layout(guides = 'collect')`) only when every panel
with a color legend maps the same set of fleets; otherwise each panel
keeps its own legend, since a shared one would misrepresent panels
covering a different fleet set (e.g. `Landings` and `Survey` are often
reported by different fleets). If none of the five slots are populated,
it prints a message and returns `NULL` invisibly instead of an empty
figure. The `Discards` panel is also omitted whenever it's populated but
every value (across sims/years/ fleets) is zero, unless
`showDiscards = TRUE`.

## See also

[plot_hist](https://msetool.openmse.com/reference/plot_hist.md),
[plot_comp](https://msetool.openmse.com/reference/plot_comp.md),
[`Landings()`](https://msetool.openmse.com/reference/catch_timeseries.md),
[`Discards()`](https://msetool.openmse.com/reference/catch_timeseries.md),
[`CPUE()`](https://msetool.openmse.com/reference/Data-accessors.md),
[`Survey()`](https://msetool.openmse.com/reference/Data-accessors.md)

## Examples

``` r
# \donttest{
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [741ms]
#> ✔ Initialized hist object [547ms]
#> ✔ Calculated equilibrium unfished conditions [487ms]
#> ✔ Calculated dynamic unfished conditions [30ms]
#> ✔ Optimized catchability (q) for final depletion [59ms]
#> ✔ Calculated MSY reference points [143ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [530ms]
#> ✔ Generated historical data [45ms]
#> ✔ `Simulate()` completed [2.9s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
dat  <- Hist@Data[[1]][[1]]

PlotLandings(dat)

PlotDiscards(dat)

PlotEffort(dat)
#> ℹ No Effort data found in this `data` object; nothing to plot.
PlotCPUE(dat)
#> ℹ No CPUE data found in this `data` object; nothing to plot.
PlotSurvey(dat)

PlotData(dat)


PlotLandings(dat, byFleet = TRUE)

PlotLandings(dat, byFleet = FALSE)

# }
```
