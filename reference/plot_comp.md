# Plot Age and Size Composition Data

Bubble plots of catch-at-age or catch-at-size composition: `Year` on the
x-axis, `Age`/size `Class` on the y-axis, and bubble area proportional
to the proportion of that year's catch falling in that age/class.
`PlotLandingsAtAge()`, `PlotDiscardsAtAge()`, `PlotLandingsAtSize()`,
and `PlotDiscardsAtSize()` plot the
[`Landings()`](https://msetool.openmse.com/reference/catch_timeseries.md)/[`Discards()`](https://msetool.openmse.com/reference/catch_timeseries.md)
`byAge`/`bySize` composition data for a
[hist](https://msetool.openmse.com/reference/hist-class.md),
[mse](https://msetool.openmse.com/reference/mse-class.md), or
[data](https://msetool.openmse.com/reference/data-class.md) object.

## Usage

``` r
PlotLandingsAtAge(
  object,
  byStock = NULL,
  byFleet = NULL,
  Sim = NULL,
  Years = NULL,
  IncHist = TRUE,
  Stocks = NULL,
  AggregateYear = NULL
)

PlotDiscardsAtAge(
  object,
  byStock = NULL,
  byFleet = NULL,
  Sim = NULL,
  Years = NULL,
  IncHist = TRUE,
  Stocks = NULL,
  AggregateYear = NULL
)

PlotLandingsAtSize(
  object,
  byStock = NULL,
  byFleet = NULL,
  Sim = NULL,
  Years = NULL,
  IncHist = TRUE,
  Stocks = NULL,
  AggregateYear = NULL
)

PlotDiscardsAtSize(
  object,
  byStock = NULL,
  byFleet = NULL,
  Sim = NULL,
  Years = NULL,
  IncHist = TRUE,
  Stocks = NULL,
  AggregateYear = NULL
)

PlotSurveyAtAge(
  object,
  byFleet = NULL,
  Sim = NULL,
  Complex = NULL,
  AggregateYear = NULL
)

PlotSurveyAtSize(
  object,
  byFleet = NULL,
  Sim = NULL,
  Complex = NULL,
  AggregateYear = NULL
)
```

## Arguments

- object:

  A [hist](https://msetool.openmse.com/reference/hist-class.md),
  [mse](https://msetool.openmse.com/reference/mse-class.md), or
  [data](https://msetool.openmse.com/reference/data-class.md) object
  (also an [om](https://msetool.openmse.com/reference/om-class.md)
  object or a list of
  [data](https://msetool.openmse.com/reference/data-class.md) objects
  for `PlotSurveyAtAge()`/`PlotSurveyAtSize()`). `Sim`, `Years`,
  `IncHist`, and `Stocks` have no effect for
  [data](https://msetool.openmse.com/reference/data-class.md) objects,
  which hold a single (stock-complex, simulation) realization.

- byStock:

  One of `TRUE`, `FALSE`, or `NULL` (default). `TRUE` facets by stock.
  `FALSE` sums counts across stocks before computing proportions; for
  `*AtSize()`, this raises an error if stocks don't all share the exact
  same size-class grid (see
  [compdata](https://msetool.openmse.com/reference/compdata-class.md)).
  `NULL` facets automatically when `object` has more than one (selected)
  stock. No effect for
  [data](https://msetool.openmse.com/reference/data-class.md) objects
  (single stock complex).

- byFleet:

  One of `TRUE`, `FALSE`, or `NULL` (default). `TRUE` facets by fleet.
  `FALSE` sums counts across fleets before computing proportions, via
  [`Landings()`](https://msetool.openmse.com/reference/catch_timeseries.md)/[`Discards()`](https://msetool.openmse.com/reference/catch_timeseries.md);
  for `*AtSize()`, this raises an error if fleets don't all share the
  exact same size-class grid, since fleets are not required to (see
  [compdata](https://msetool.openmse.com/reference/compdata-class.md)).
  `NULL` facets automatically when `object` has more than one fleet.

- Sim:

  Integer or `NULL` (default). For
  [hist](https://msetool.openmse.com/reference/hist-class.md)/[mse](https://msetool.openmse.com/reference/mse-class.md)
  objects, which simulation replicate to plot. `NULL` takes the median
  proportion across all simulations (computed per simulation, then
  summarised), rather than the median of raw counts. For
  `PlotSurveyAtAge()`/`PlotSurveyAtSize()`, the simulation whose data
  are plotted; `NULL` takes the first.

- Years:

  Optional numeric vector. Subset the time series to these years before
  plotting.

- IncHist:

  Logical. For [mse](https://msetool.openmse.com/reference/mse-class.md)
  objects, include the historical period? Default `TRUE`. No effect for
  [hist](https://msetool.openmse.com/reference/hist-class.md) objects.

- Stocks:

  Character or numeric vector. Restrict the plot to specific stocks,
  either by name (matching
  [`StockNames()`](https://msetool.openmse.com/reference/Names.md)) or
  by index. Default `NULL` (all stocks).

- AggregateYear:

  Logical or `NULL`. For a seasonal
  [data](https://msetool.openmse.com/reference/data-class.md) object
  (`object@Seasons > 1`), whether to sum the composition counts over the
  seasons of each calendar year (via
  [`AnnualData()`](https://msetool.openmse.com/reference/AnnualData.md))
  before computing proportions. `NULL` (default) aggregates and prints a
  note on how to plot by season instead; `TRUE` aggregates without the
  note; `FALSE` plots every seasonal time step. No effect for
  non-seasonal data or for
  [hist](https://msetool.openmse.com/reference/hist-class.md)/[mse](https://msetool.openmse.com/reference/mse-class.md)
  objects.

- Complex:

  Integer or character, or `NULL` (default: the first).
  `PlotSurveyAtAge()`/`PlotSurveyAtSize()` only. The complex (by
  position or name) to plot when `object` holds data for more than one
  complex.

## Value

A `ggplot` object, or `NULL` invisibly if the relevant
[data](https://msetool.openmse.com/reference/data-class.md) slot isn't
populated.

## Details

`PlotSurveyAtAge()` and `PlotSurveyAtSize()` plot the `SurveyAtAge` and
`SurveyAtSize` slots of a
[data](https://msetool.openmse.com/reference/data-class.md) object: the
survey age or size compositions. `object` can also be an
[om](https://msetool.openmse.com/reference/om-class.md) object (its
`Data`), a [hist](https://msetool.openmse.com/reference/hist-class.md)
object (its simulated `Data`), or a list of
[data](https://msetool.openmse.com/reference/data-class.md) objects, as
for
[`PlotSurvey()`](https://msetool.openmse.com/reference/plot_data.md);
one simulation and complex is plotted (the first by default, with a
message; see `Sim` and `Complex`). A slot holding a list named by stock
is faceted by stock.

Proportions are computed within each `Year` (and `Stock`/`Fleet`/`MP`
panel), i.e. each year's bubbles sum to 1 within a panel, making years
with very different total catch comparable and cohorts easier to track
visually. For
[hist](https://msetool.openmse.com/reference/hist-class.md)/[mse](https://msetool.openmse.com/reference/mse-class.md)
objects with `Sim = NULL`, proportions are computed per simulation and
then summarised with the median across simulations, cell by cell – not
the proportion of median counts.

Panels are faceted by whichever of `Stock`, `Fleet`, and `MP` have more
than one level after filtering (`MP` always facets when
[mse](https://msetool.openmse.com/reference/mse-class.md) objects have
more than one MP – there is no color channel free for it, since bubble
size already encodes proportion).

If the relevant `*AtAge`/`*AtSize` data is not populated for a
[data](https://msetool.openmse.com/reference/data-class.md) object, or
every value is zero or missing, the function prints an informational
message and returns `NULL` invisibly rather than plotting an empty
panel. Years (per fleet) with no catch sampled are omitted. For a
[data](https://msetool.openmse.com/reference/data-class.md) object the
plot is titled with the slot (e.g. "Landings at Age", followed by the
fleet or survey name when only one is plotted), and the y-axis label
includes the slot's `Units` (e.g. "Age (years)") when set.

## See also

[`Landings()`](https://msetool.openmse.com/reference/catch_timeseries.md),
[`Discards()`](https://msetool.openmse.com/reference/catch_timeseries.md),
[compdata](https://msetool.openmse.com/reference/compdata-class.md)

## Examples

``` r
Hist <- Simulate(SingleStockOM, nSim = 2, control = SimControl(CalcCatchAtSize = TRUE))
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [720ms]
#> ✔ Initialized hist object [501ms]
#> ✔ Calculated equilibrium unfished conditions [479ms]
#> ✔ Calculated dynamic unfished conditions [30ms]
#> ✔ Optimized catchability (q) for final depletion [60ms]
#> ✔ Calculated MSY reference points [138ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated historical catch-at-size [11ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [532ms]
#> ✔ Generated historical data [46ms]
#> ✔ `Simulate()` completed [2.8s]
PlotLandingsAtAge(Hist)

PlotLandingsAtSize(Hist)

PlotLandingsAtSize(Hist, Sim = 2)


dat <- Hist@Data[[1]][[1]]
PlotLandingsAtSize(dat)
#> ℹ No LandingsAtSize data found in this `data` object; nothing to plot.

# \donttest{
MSE <- Project(Hist, ExampleMPs())
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 3 MPs ───────────────
#> ✔ Prepared projections [89ms]
#> ✔ [1/3] CurrentEffort [1.2s]
#> ✔ [2/3] CurrentCatch [1.6s]
#> ✔ [3/3] AverageCatch [1.6s]
#> ✔ `Project()` completed [4.8s]
#> ! 2 warnings recorded. Use `Log(mse)` to view.
PlotDiscardsAtSize(MSE)

# }
```
