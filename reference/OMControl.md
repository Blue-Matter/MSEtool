# Operating Model Control Settings

Access and replace the simulation control slots of an
[om](https://msetool.openmse.com/reference/om-class.md) object:
`Control`, `maxF`, `Seed`, and `pStar`. Each accessor also accepts a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object, acting
on its embedded `OM`.

## Usage

``` r
pStar(x)

pStar(x) <- value

maxF(x)

maxF(x) <- value

Seed(x)

Seed(x) <- value

Control(x)

Control(x) <- value
```

## Arguments

- x:

  An [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- value:

  The value to assign to the slot.

## Value

- `Control()`, `maxF()`, `Seed()`, and `pStar()` return the value of the
  slot.

- Replacement functions return `x` with the slot updated to `value`.

## Details

- `maxF()`: maximum allowable instantaneous fishing mortality.

- `Seed()`: random number generator seed. Changing `Seed` after the OM
  is populated does not redraw values already generated; see
  [`OM()`](https://msetool.openmse.com/reference/OM.md).

- `pStar()`: percentile applied to stochastic management advice.

- `Control()`: the named list of optional settings described below.

`maxF` and `Seed` can only be replaced in
[om](https://msetool.openmse.com/reference/om-class.md) objects.
`Control` and `pStar` can also be replaced in
[hist](https://msetool.openmse.com/reference/hist-class.md) objects, and
take effect in the next
[`Project()`](https://msetool.openmse.com/reference/Project.md).

`OM@Control` is a named list of optional settings that modify how an
[om](https://msetool.openmse.com/reference/om-class.md) operating model
is simulated and projected. Every setting has a default, so `OM@Control`
can be empty.

Add or change individual settings with `Control(OM)$Setting <- value`.
`Control(OM) <- list(...)` replaces the whole list. Unrecognised names
produce a warning in
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) and
are otherwise ignored.

## Simulation settings

Used by
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md):

|  |  |  |
|----|----|----|
| Setting | Default | Description |
| `MSYType` | `'Removals'` | `'Removals'` or `'Landings'`. Whether MSY-based and other F reference points are defined in terms of total removals (landings + dead discards) or landings only. Passed as `type` to [`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md) and [`CalcRefPoints()`](https://msetool.openmse.com/reference/CalcRefPoints.md). |
| `RefYears` | `NULL` | Year(s) of biological and fishery parameters used to calculate reference points. `NULL` uses the final historical year. Passed as `Years` to [`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md) and [`CalcRefPoints()`](https://msetool.openmse.com/reference/CalcRefPoints.md). |
| `CorrelatedRecDevs` | `NULL` | Multi-stock OMs only. Which stocks' projection recruitment deviations are correlated, using the correlation of their historical deviations. `NULL`: stocks whose historical deviations (`SRR@RecDevHist`) were supplied, e.g. imported from an assessment. `TRUE`: all stocks. `FALSE`: none. Projection deviations always have standard deviation `SRR@SD` and autocorrelation `SRR@AC`, and stocks with identical historical deviations share one series; see [`GenMultiStockRecDevs()`](https://msetool.openmse.com/reference/GenMultiStockRecDevs.md). |
| `BackCalcEffort` | `TRUE` | Whether effort is replaced by the effort implied by realised F when the `maxF` constraint binds. Applies to historical and projection time steps. |
| `RefYield` | `list(lastnTS = 5)` | Used when reference yield is calculated (see [`SimControl()`](https://msetool.openmse.com/reference/SimControl.md)). `lastnTS`: number of final projection *years* averaged. |
| `DataOM` | `NULL` | Operating model quantities passed to MPs; see the `DataOM` section. |

## Projection settings

Used by [`Project()`](https://msetool.openmse.com/reference/Project.md)
and [`runMSE()`](https://msetool.openmse.com/reference/runMSE.md):

|  |  |  |
|----|----|----|
| Setting | Default | Description |
| `SeasonalAllocationYears` | `5` | Seasonal OMs only. Number of recent historical years pooled to derive the seasonal allocation of annual advice. |
| `StockTargeting` | `list(n_recent = 5)` | Multi-stock OMs only. `n_recent`: number of recent historical years used to identify stocks that are no longer targeted; see [`GenerateStockTargeting()`](https://msetool.openmse.com/reference/GenerateStockTargeting.md). |
| `EffortOptim` | `list(lambda_scale = 1, n_recent = 5, maxEval = 500)` | Multi-complex OMs only. Settings for the solver that resolves fleet effort from TACs across complexes. `lambda_scale`: scales the penalty on year-to-year change in a fleet's targeting mix. `n_recent`: number of recent years used to determine which complexes are active. `maxEval`: maximum solver evaluations. |
| `ProjectChunks` | `NULL` | Number of simulation chunks projected per MP. `NULL` uses one chunk per parallel worker, or one chunk when `parallel = FALSE`. Results do not depend on the number of chunks. |
| `DataOM` | `NULL` | See the `DataOM` section. |

## DataOM

`DataOM` passes true operating model quantities to MPs, for example to
build reference or "perfect information" MPs. The selected slots of the
[hist](https://msetool.openmse.com/reference/hist-class.md) object are
added to `Data@Misc$DataOM` (a
[hist](https://msetool.openmse.com/reference/hist-class.md) object
subset to the current simulation) each time the MP is called.

Any slot of [hist](https://msetool.openmse.com/reference/hist-class.md)
except `Data` can be requested, e.g. `Reference`, `Unfished`, `Number`,
`Biomass`, `SBiomass`, `Landings`, `Effort`, `FDead`. `DataOM` accepts:

- `TRUE`: all slots.

- A character vector of slot names, e.g. `c('Biomass', 'Number')`.

- A named logical list, e.g. `list(Biomass = TRUE, Number = TRUE)`.
  Elements set to `FALSE` are not included.

Parts of a slot can be requested with a slot path, either as a string
with `@` between slot names or as a nested named list. For example, the
true fleet selectivity only:

    Control(OM)$DataOM <- 'OM@Fleet@Selectivity'
    Control(OM)$DataOM <- list(OM = list(Fleet = list(Selectivity = TRUE)))

Only the requested slots are filled; all other slots keep their empty
defaults. A path through a list of stocks or fleets (e.g. `OM@Stock`,
`OM@Fleet`) applies to every element, so the example above gives
`Data@Misc$DataOM@OM@Fleet[[stock]][[fleet]]@Selectivity` for every
stock and fleet. Requesting a smaller part of the `OM` slot reduces the
time and memory used by each MP call, especially for multi-stock OMs.

In `OM@Control$DataOM`, elements named after a
[hist](https://msetool.openmse.com/reference/hist-class.md) slot apply
to every MP. Any other element name is treated as the name of an MP, and
its value (in any of the forms above, or `FALSE`) applies to that MP
only:

    Control(OM)$DataOM <- TRUE                               # all slots, every MP
    Control(OM)$DataOM <- c('Biomass', 'Number')             # these slots, every MP
    Control(OM)$DataOM <- list(Reference = TRUE,             # every MP
                               myMP = c('Biomass', 'Number'),# myMP only
                               MP2  = FALSE)                 # nothing for MP2

MP functions can also request slots with a `DataOM` attribute, in the
same forms:

    attr(myMP, 'DataOM') <- c('Reference', 'Biomass', 'OM@Fleet@Selectivity')

The slots passed to an MP are:

- the MP's entry in `OM@Control$DataOM`, if there is one;

- otherwise, the union of the OM-wide slots in `OM@Control$DataOM` and
  the MP's `DataOM` attribute.

MP-specific entries are matched against the MP names used in
[`Project()`](https://msetool.openmse.com/reference/Project.md).
[`TuneMP()`](https://msetool.openmse.com/reference/TuneMP.md) projects
renamed copies of the MP, so use the MP attribute or OM-wide slots for
MPs that are tuned.

During projections, time-series slots (e.g. `Number`, `Biomass`,
`Landings`, `Effort`) include only the time steps before the one the
advice applies to (`Data@Misc$AdviceYear`). `OM`, `Unfished`, and
`Reference` (and any paths within them) include all time steps.

The reference MPs (see
[ReferenceMPs](https://msetool.openmse.com/reference/ReferenceMPs.md))
set `attr(MP, 'DataOM') <- list(Reference = TRUE)`. An MP that calls one
of them internally needs `Reference` too, either from its own `DataOM`
attribute or from `OM@Control$DataOM`.

## Internal settings

`CalcCatchAtSizeNeeded`, `CalcCatchAtSizeCpp`, and `DataCV` are set
internally by
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) and
should not be modified. `DataCV` holds the default reported data CVs
from
[`SimControl()`](https://msetool.openmse.com/reference/SimControl.md).

## See also

[`OM()`](https://msetool.openmse.com/reference/OM.md),
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md),
[`Project()`](https://msetool.openmse.com/reference/Project.md),
[`SimControl()`](https://msetool.openmse.com/reference/SimControl.md)

Other om:
[`CatchFrac()`](https://msetool.openmse.com/reference/FleetAllocation.md),
[`ComplexOM`](https://msetool.openmse.com/reference/ComplexOM.md),
[`Complexes()`](https://msetool.openmse.com/reference/Complexes.md),
[`DataLag()`](https://msetool.openmse.com/reference/DataLag.md),
[`EffortAllocation()`](https://msetool.openmse.com/reference/EffortAllocation.md),
[`Herm()`](https://msetool.openmse.com/reference/Herm.md),
[`HermOM`](https://msetool.openmse.com/reference/HermOM.md),
[`HistoricalWeight()`](https://msetool.openmse.com/reference/SeasonalAllocation.md),
[`InterimAdvice()`](https://msetool.openmse.com/reference/InterimAdvice.md),
[`Interval()`](https://msetool.openmse.com/reference/Interval.md),
[`MPStartYear()`](https://msetool.openmse.com/reference/MPStartYear.md),
[`MultiStockOM`](https://msetool.openmse.com/reference/MultiStockOM.md),
[`OM()`](https://msetool.openmse.com/reference/OM.md),
[`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md),
[`SeasonalSpatialOM`](https://msetool.openmse.com/reference/SeasonalSpatialOM.md),
[`SingleStockOM`](https://msetool.openmse.com/reference/SingleStockOM.md),
[`StockTargeting()`](https://msetool.openmse.com/reference/StockTargeting.md),
[`TwoFleetOM`](https://msetool.openmse.com/reference/TwoFleetOM.md),
[`om-class`](https://msetool.openmse.com/reference/om-class.md),
[`stocktransition-class`](https://msetool.openmse.com/reference/stocktransition-class.md)

## Examples

``` r
OM <- SingleStockOM
pYear(OM) <- 10
maxF(OM) <- 2
Control(OM)$MSYType <- 'Landings'
Control(OM)$DataOM  <- list(Reference = TRUE)

myMP <- function(Data) {
  B <- Data@Misc$DataOM@Biomass
  refFMSY(Data)
}
class(myMP) <- 'mp'
attr(myMP, 'DataOM') <- 'Biomass'

# \donttest{
Hist <- Simulate(OM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [672ms]
#> ✔ Initialized hist object [532ms]
#> ✔ Calculated equilibrium unfished conditions [493ms]
#> ✔ Calculated dynamic unfished conditions [27ms]
#> ✔ Optimized catchability (q) for final depletion [89ms]
#> ✔ Calculated MSY reference points [105ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [555ms]
#> ✔ Generated historical data [49ms]
#> ✔ `Simulate()` completed [2.8s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
MSE  <- Project(Hist, MPs = c('refFMSY', 'myMP'))
#> Error in .ResolveMPs(MPs): MP "myMP" not found.
# }
```
