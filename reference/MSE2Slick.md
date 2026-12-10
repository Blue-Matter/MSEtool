# Convert an `mse` Object to a Slick Object

Converts an [mse](https://msetool.openmse.com/reference/mse-class.md)
object (or a list of
[mse](https://msetool.openmse.com/reference/mse-class.md) objects) into
a
[`Slick::Slick()`](https://slick.bluematterscience.com/reference/Slick-class.html)
data object for interactive visualization in the [Slick
App](https://shiny.bluematterscience.com/app/slick).

## Usage

``` r
MSE2Slick(
  MSE,
  Title = NULL,
  Subtitle = "",
  Author = "",
  Email = "",
  Institution = "",
  Introduction = "",
  Date = NULL,
  PMs = NULL,
  BoxplotPMs = NULL,
  QuiltPMs = NULL,
  SpiderPMs = NULL,
  TradeoffPMs = NULL,
  TimeseriesCode = NULL,
  TimeseriesLabel = NULL,
  TimeseriesDescription = NULL,
  TimeseriesTarget = NULL,
  TimeseriesLimit = NULL,
  SeasonalBasis = c("RefSeason", "Mean"),
  KobeComplex = NULL,
  KobeYears = NULL,
  KobeLimit = c(0.4, 1),
  MPCode = NULL,
  MPLabel = NULL,
  MPDescription = NULL,
  Design = NULL,
  AutoPreset = TRUE,
  OMsPreset = NULL,
  MPsPreset = NULL,
  BoxplotPreset = NULL,
  QuiltPreset = NULL,
  SpiderPreset = NULL,
  TradeoffPreset = NULL
)
```

## Arguments

- MSE:

  An [mse](https://msetool.openmse.com/reference/mse-class.md) object or
  a named list of
  [mse](https://msetool.openmse.com/reference/mse-class.md) objects,
  where each element represents a different OM. All objects in the list
  must have identical MPs, number of simulations, number of time steps,
  and stock complexes.

- Title:

  Character, or `NULL` (default). `NULL` uses `MSE@OM@Name` (or the
  first list element's, when `MSE` is a list).

- Subtitle, Author, Email, Institution, Introduction:

  Character. Optional metadata, all default `""`.

- Date:

  `Date`, or `NULL` (default) for
  [`Sys.Date()`](https://rdrr.io/r/base/Sys.time.html).

- PMs:

  A list of performance-metric specs, shared by default across
  `Boxplot`/`Quilt`/`Spider`/`Tradeoff`. `NULL` (default) uses
  [`DefaultSlickPMs()`](https://msetool.openmse.com/reference/DefaultSlickPMs.md).
  See Details.

- BoxplotPMs, QuiltPMs, SpiderPMs, TradeoffPMs:

  Per-panel overrides for `PMs`, or `NULL` (default) to fall back to it.
  See Details.

- TimeseriesCode:

  Character. The variables of the `Timeseries` panel, or `NULL`
  (default) for `c('SB_SBMSY', 'F_FMSY', 'Landings')`. See Details.

- TimeseriesLabel, TimeseriesDescription:

  Character, one per `TimeseriesCode`, or `NULL` (default) for the codes
  and built-in descriptions.

- TimeseriesTarget, TimeseriesLimit:

  Numeric vectors named by `TimeseriesCode`, or `NULL` (default). The
  target and limit lines of the `Timeseries` panel. The defaults are a
  target of `1` for `SB_SBMSY` and `F_FMSY`, and limits of `0.4` for
  `SB_SBMSY` and `1` for `F_FMSY`; entries given here replace them.

- SeasonalBasis:

  Character. For seasonal OMs, the annual value of the `Timeseries`
  variables that are not summed over the seasons: `'RefSeason'`
  (default) or `'Mean'`. See Details.

- KobeComplex:

  Character, or `NULL` (default: the first complex). Which stock/complex
  the Kobe plot shows, when `MSE` has more than one.

- KobeYears:

  Numeric, or `NULL` (default: the years the MPs are active,
  [`PMYears()`](https://msetool.openmse.com/reference/PMYears.md)). The
  calendar years of the Kobe plot.

- KobeLimit:

  Numeric, length 2. The limits of SB/SBMSY and F/FMSY in the Kobe plot.
  Default `c(0.4, 1)`.

- MPCode, MPLabel, MPDescription:

  Overrides for the per-MP display text, or `NULL` (default). See
  Details.

- Design:

  The OM factorial design, or `NULL` (default) for a single `Scenario`
  factor built from the `MSE` list names. See Details.

- AutoPreset:

  Logical. Auto-populate `OMs@Preset` from `Design`? Default `TRUE`. See
  Details.

- OMsPreset, MPsPreset, BoxplotPreset, QuiltPreset, SpiderPreset,
  TradeoffPreset:

  Preset buttons for the App, or `NULL` (default) for none (except
  `OMs`, which still gets `AutoPreset`'s buttons). See Details.

## Value

A
[`Slick::Slick()`](https://slick.bluematterscience.com/reference/Slick-class.html)
object ready for use with
[`Slick::App()`](https://slick.bluematterscience.com/reference/App.html).

## Details

A
[`Slick::Slick()`](https://slick.bluematterscience.com/reference/Slick-class.html)
object is a standardized data structure containing MSE results, MP
metadata, and performance indicators. It can be passed directly to
[`Slick::App()`](https://slick.bluematterscience.com/reference/App.html)
for interactive exploration, or saved and uploaded to the online Slick
App.

When `MSE` is a list, each element should represent a different
Operating Model (OM) tested with the same set of MPs.

All [mse](https://msetool.openmse.com/reference/mse-class.md) objects in
the list must have identical MPs, number of simulations, number of time
steps, and stock complexes.

The resulting
[`Slick::Slick()`](https://slick.bluematterscience.com/reference/Slick-class.html)
object includes:

- **MPs**: management procedure codes, labels, and display colours.

- **OMs**: one factor level per list element of `MSE` (see `Design`).

- **Kobe**: annual SB/SBMSY and F/FMSY in the years the MPs are active
  (`KobeYears`). Kobe is single-stock so for a multi-complex OM,
  `KobeComplex` selects which one to show (default: the first).

- **Timeseries**: annual time series for the historical and projection
  periods (see `TimeseriesCode`).

- **Boxplot/Quilt/Spider/Tradeoff**: driven by `PMs`, a flexible list of
  performance-metric specs (see `PMs` below). Each is evaluated against
  every complex in every OM.

`PMs` (and the per-panel `BoxplotPMs`/`QuiltPMs`/`SpiderPMs`/
`TradeoffPMs` overrides) is a list of performance-metric specifications.
Each element is one of:

- a `PM_*` function, e.g. `PM_Status` for
  [`PM_Status()`](https://msetool.openmse.com/reference/PM.md);

- a list
  `list(PM, Args = list(), Code = NULL, Label = NULL, Description = NULL)`
  (`fun` and `args` are accepted for `PM` and `Args`), e.g.
  `list(PM = PM_Yield, Args = list(Years = 2030:2039), Code = 'Yield_Short')`;

- a call, e.g. `quote(PM_Status(Years = 2030:2039))`, evaluated in the
  environment `MSE2Slick()` is called from.

`Code`, `Label`, and `Description` default to the `Name` and `Caption`
of the [pm](https://msetool.openmse.com/reference/pm-class.md) object.
The codes must be unique, so give a `Code` when the same PM function is
used more than once (e.g. with different `Years`; see
[`PMYears()`](https://msetool.openmse.com/reference/PMYears.md)). Each
per-panel override falls back to `PMs` when `NULL`; a spec list is only
evaluated once even when shared across panels.

A PM is a probability if its `Prob` is not all `NA` (e.g.
[`PM_Status()`](https://msetool.openmse.com/reference/PM.md),
[`PM_Safety()`](https://msetool.openmse.com/reference/PM.md),
[`PM_FFMSY()`](https://msetool.openmse.com/reference/PM.md) with a
`Ref`), and a statistic otherwise (e.g.
[`PM_Yield()`](https://msetool.openmse.com/reference/PM.md),
[`PM_MinStatus()`](https://msetool.openmse.com/reference/PM.md),
[`PM_AAVY()`](https://msetool.openmse.com/reference/PM.md)). The
`Boxplot` and `Quilt` show the per-simulation `Prob` of a probability
and the per-simulation `Stat` of a statistic, and the `Tradeoff` and
`Spider` the `Mean` over simulations. The `Quilt` colour scale of a
probability spans 0 to 1. In the `Spider`, which needs values from 0 to
1, a statistic is divided by its largest absolute value among the MPs in
each OM; a statistic that is 0 for every MP is left at 0.

`TimeseriesCode` selects the variables of the `Timeseries` panel, one
value per calendar year: `'SB_SBMSY'`, `'F_FMSY'` (see
[`SB_SBMSY()`](https://msetool.openmse.com/reference/relative_ref.md),
[`F_FMSY()`](https://msetool.openmse.com/reference/relative_ref.md)),
`'SB_SB0'` (spawning biomass relative to equilibrium unfished spawning
biomass), `'SBiomass'`, `'Landings'`, `'Removals'`, and `'TAC'` (the TAC
in effect, projection years only). Other entries must name functions
that accept an [mse](https://msetool.openmse.com/reference/mse-class.md)
object and return a tidy data frame with columns `Sim`, `Year`, `MP`,
`Period`, and `Value`. In seasonal OMs, catches and F are summed over
the seasons of each calendar year and the TAC is the mean over the
seasons; other variables are taken in the reference season of each year
(`SeasonalBasis = 'RefSeason'`, the season of the MSY reference points;
see [`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md))
or are the mean over the seasons (`SeasonalBasis = 'Mean'`).

`MPCode`/`MPLabel`/`MPDescription` set the resulting `Slick` object's
`MPs@Code`/`Label`/`Description`. Each is `NULL` (default
`MPCode`/`MPLabel` fall back to `names(MSE@MPs)`, `MPDescription` is
left unset).

`Design` gives each OM's level along one or more factorial-design
factors (e.g. `M`, steepness), as a `data.frame` (one row per OM, one
column per factor) or an equivalent named list of length-`nOM` vectors.
The per-factor level catalog Slick needs (`OMs@Factors`) is derived
automatically from the unique values in each column; `NULL` (default)
uses a single `Scenario` factor built from the `MSE` list names (or
`"OM1"`, `"OM2"`, ... if unnamed).

When `Design` is supplied and `MSE` has more than one element, `MSE`
must be a *named* list.

`AutoPreset` (default `TRUE`) auto-populates `OMs@Preset` with one
button per unique level of each `Design` column, unless `OMsPreset`
overrides it entirely; ignored when `Design` is `NULL`.
`MPsPreset`/`BoxplotPreset`/
`QuiltPreset`/`SpiderPreset`/`TradeoffPreset` are pass-throughs (a named
list of MP or PI indices into that object's own `Code`; see
[`Slick::Preset()`](https://slick.bluematterscience.com/reference/Preset.html)).

## See also

[`Slick::Slick()`](https://slick.bluematterscience.com/reference/Slick-class.html),
[`Slick::App()`](https://slick.bluematterscience.com/reference/App.html),
[mse](https://msetool.openmse.com/reference/mse-class.md),
[`DefaultSlickPMs()`](https://msetool.openmse.com/reference/DefaultSlickPMs.md),
[PM](https://msetool.openmse.com/reference/PM.md),
[`PMYears()`](https://msetool.openmse.com/reference/PMYears.md)

openMSE Technical Manual:
[Slick](https://docs.openmse.com/results-slick.html)

## Examples

``` r
# \donttest{
if (requireNamespace('Slick', quietly = TRUE)) {
  OM <- SingleStockOM
  pYear(OM) <- 10
  MSE <- runMSE(OM, MPs = c('CurrentEffort', 'CurrentCatch'), nSim = 2)
  Slick <- MSE2Slick(MSE)
}
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [713ms]
#> ✔ Initialized hist object [524ms]
#> ✔ Calculated equilibrium unfished conditions [474ms]
#> ✔ Calculated dynamic unfished conditions [26ms]
#> ✔ Optimized catchability (q) for final depletion [82ms]
#> ✔ Calculated MSY reference points [107ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [558ms]
#> ✔ Generated historical data [47ms]
#> ✔ `Simulate()` completed [2.8s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 2 MPs ───────────────
#> ✔ Prepared projections [122ms]
#> ✔ [1/2] CurrentEffort [408ms]
#> ✔ [2/2] CurrentCatch [519ms]
#> ✔ `Project()` completed [1.2s]
#> ! 2 warnings, 1 assumption recorded. Use `Log(mse)` to view.
# }

if (FALSE) { # \dontrun{
Slick::App(slick=Slick)

# Multiple OMs, custom PMs
OM_LowM <- SingleStockOM
OM_LowM@Stock[[1]]@NaturalMortality@Pars$M <- c(0.25, 0.3)
OM_HighM <- SingleStockOM
OM_HighM@Stock[[1]]@NaturalMortality@Pars$M <- c(0.5, 0.55)
MSE_Base  <- runMSE(SingleStockOM, MPs = ExampleMPs())
MSE_LowM  <- runMSE(OM_LowM, MPs = ExampleMPs())
MSE_HighM <- runMSE(OM_HighM, MPs = ExampleMPs())
Slick <- MSE2Slick(
  list(Base = MSE_Base, LowM = MSE_LowM, HighM = MSE_HighM),
  Design = list(M = c('Base', 'Low', 'High')),
  PMs = list(
    PM_Status,
    list(PM = PM_Safety, Args = list(Lim = 0.4), Code = 'Safety'),
    list(PM = PM_Yield, Args = list(Years = PMYears(MSE_Base, 'first', 10)), Code = 'Yield_early'),
    list(PM = PM_Yield, Args = list(Years = PMYears(MSE_Base, 'last', 10)), Code = 'Yield_late')
  )
)
Slick::App(slick=Slick)

# The same PM over windows of years, probabilities and statistics
Slick <- MSE2Slick(
  MSE,
  PMs = list(
    list(PM = PM_Status, Code = 'PGK', Label = 'P(Kobe green)'),
    list(PM = PM_Status, Args = list(Years = PMYears(MSE, 'first', 10)),
         Code = 'PGK_Short', Label = 'P(Kobe green) (years 1-10)'),
    list(PM = PM_Red, Code = 'PRed', Label = 'P(Kobe red)'),
    list(PM = PM_MinStatus, Code = 'SB_SBMSY_Min', Label = 'Minimum SB/SBMSY'),
    list(PM = PM_FFMSY, Args = list(Ref = 1.4), Code = 'PLim_F',
         Label = 'P(F < 1.4 FMSY)'),
    list(PM = PM_Yield, Code = 'Yield', Label = 'Mean catch'),
    list(PM = PM_AAVY, Args = list(IncludeFirst = TRUE), Code = 'AAV_TAC',
         Label = 'Mean TAC change'),
    list(PM = PM_TACLimited, Code = 'P_TACLimited', Label = 'P(TAC change limited)')
  ),
  TimeseriesCode = c('SB_SBMSY', 'F_FMSY', 'SB_SB0', 'Removals', 'TAC'),
  TimeseriesLimit = c(SB_SBMSY = 0.4, F_FMSY = 1.4),
  KobeLimit = c(0.4, 1.4)
)
} # }
```
