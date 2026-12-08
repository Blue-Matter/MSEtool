# OM Constructor and Accessor

Construct an [om](https://msetool.openmse.com/reference/om-class.md)
object defining the complete specification of an operating model (OM)
for use in Management Strategy Evaluation (MSE), or extract the `OM`
slot from an enclosing object.

## Usage

``` r
OM(
  Name = "A new OM object",
  Agency = "",
  Author = "",
  Email = "",
  Region = "",
  Latitude = NULL,
  Longitude = NULL,
  Sponsor = "",
  nSim = 48,
  nYear = 20,
  pYear = 30,
  CurrentYear = as.numeric(format(Sys.Date(), "%Y")),
  Seasons = 1,
  RefSeason = NULL,
  RefEffortYears = NULL,
  Stock = NULL,
  Fleet = NULL,
  Obs = NULL,
  Imp = NULL,
  Data = NULL,
  DataLag = 0,
  CatchFrac = NULL,
  FleetAllocation = NULL,
  HistoricalWeight = NULL,
  SeasonalAllocation = NULL,
  EffortAllocation = NULL,
  Complexes = NULL,
  Herm = NULL,
  Relations = NULL,
  StockTargeting = NULL,
  Interval = 1,
  MPStartYear = NULL,
  InterimAdvice = NULL,
  nReps = 1,
  pStar = 0.5,
  maxF = 3,
  Seed = 101,
  Control = NULL,
  Misc = list(),
  Source = NULL
)

OM(x) <- value
```

## Arguments

- Name:

  Character. Name of the operating model. Default `"A new OM object"`.

  If `Name` is an S4 object with an `OM` slot (e.g. a
  [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object),
  `OM()` returns that slot directly rather than constructing a new
  object. See *Pass-Through Access* in Details.

- Agency:

  Character. Name of the agency responsible for management. Supports
  Markdown. Default `""`.

- Author:

  Character vector. Name(s) of the author(s) of the operating model.
  Default `""`.

- Email:

  Character vector. Email address(es) corresponding to `Author`.
  Supports Markdown. Default `""`.

- Region:

  Character. Name of the geographic region of the fishery. Default `""`.

- Latitude:

  Numeric. Latitude (decimal degrees) of the centre of `Region`. Default
  `NULL`.

- Longitude:

  Numeric. Longitude (decimal degrees) of the centre of `Region`.
  Default `NULL`.

- Sponsor:

  Character. Organisation sponsoring development of the operating model.
  Supports Markdown. Default `""`.

- nSim:

  Positive integer. Number of stochastic simulations. Default `48`.

- nYear:

  Numeric. Number of historical years. Default `20`.

- pYear:

  Numeric. Number of projection years. Default `30`.

- CurrentYear:

  Integer. Final historical calendar year of the operating model.
  Default is the current system year.

- Seasons:

  Integer. Number of seasons per year. Default `1`.

- RefSeason:

  Integer vector or `NULL`. Only used for `Seasons > 1`. Reference
  season(s) for reporting equilibrium/MSY reference points. Default
  `NULL`. See
  [`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md).

- RefEffortYears:

  Numeric vector or `NULL`. Only used for `Seasons > 1`. Historical
  year(s) fixing the seasonal shape of fishing mortality for reference
  point calculation. Default `NULL`. See
  [`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md).

- Stock:

  A [stock](https://msetool.openmse.com/reference/stock-class.md) object
  or named list of
  [stock](https://msetool.openmse.com/reference/stock-class.md) objects.
  Default `NULL`. See
  [`Stock()`](https://msetool.openmse.com/reference/Stock.md) for
  construction and pass-through access.

- Fleet:

  A hierarchical named list of
  [fleet](https://msetool.openmse.com/reference/fleet-class.md) objects
  indexed by stock then fleet. Each stock must have the same number of
  fleets. Default `NULL`. See
  [`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) for
  construction and pass-through access.

- Obs:

  A hierarchical named list of
  [obs](https://msetool.openmse.com/reference/obs-class.md) objects
  indexed by stock complex, then by fleet or index. Default `NULL`. See
  [`Obs()`](https://msetool.openmse.com/reference/Obs.md) for
  construction and pass-through access.

- Imp:

  A hierarchical named list of
  [imp](https://msetool.openmse.com/reference/imp-class.md) objects
  indexed by stock complex, then by fleet. Default `NULL`. See
  [`Imp()`](https://msetool.openmse.com/reference/Imp.md) for
  construction and pass-through access.

- Data:

  A [data](https://msetool.openmse.com/reference/data-class.md) object,
  or a list of
  [data](https://msetool.openmse.com/reference/data-class.md) objects
  with one per stock complex, named by complex. Default `NULL`. See
  [`Data()`](https://msetool.openmse.com/reference/Data.md) for
  construction and pass-through access.

- DataLag:

  Integer. Number of years that data are lagged relative to management
  implementation. Default `0`. See
  [`DataLag()`](https://msetool.openmse.com/reference/DataLag.md).

- CatchFrac:

  List. Named list of length 0 or `nStock(OM)`, giving the historical
  fleet split of catch used as a catchability calibration target.
  Default `NULL`. See
  [`FleetAllocation()`](https://msetool.openmse.com/reference/FleetAllocation.md).

- FleetAllocation:

  List. Named list of length 0 or the number of stock complexes,
  controlling how the TAC is split among fleets during projection.
  Default `NULL`. See
  [`FleetAllocation()`](https://msetool.openmse.com/reference/FleetAllocation.md).

- HistoricalWeight:

  List. Named list of length 0 or the number of stock complexes, giving
  the weight placed on the historical seasonal pattern (vs. the
  population abundance pattern) when `SeasonalAllocation` is derived.
  Default `NULL`. See
  [`SeasonalAllocation()`](https://msetool.openmse.com/reference/SeasonalAllocation.md).

- SeasonalAllocation:

  List. Named list of length 0 or the number of stock complexes,
  controlling how a periodically-set TAC is split across the seasons of
  the interval it covers. Default `NULL`. See
  [`SeasonalAllocation()`](https://msetool.openmse.com/reference/SeasonalAllocation.md).

- EffortAllocation:

  List. Named list of length 0 or the number of stock complexes,
  splitting a scalar absolute Effort recommendation across fleets.
  Default `NULL`. See
  [`EffortAllocation()`](https://msetool.openmse.com/reference/EffortAllocation.md).

- Complexes:

  List. Defines stock complexes for data aggregation and management.
  Default `NULL`.

- Herm:

  A list of
  [stocktransition](https://msetool.openmse.com/reference/stocktransition-class.md)
  objects (built via
  [`Herm()`](https://msetool.openmse.com/reference/Herm.md)), one per
  `From`/`To` stock pair, defining age-dependent reclassification of
  individuals between stocks (e.g. sequential hermaphroditism). Default
  `NULL`.

- Relations:

  List. Biological or ecological relationships among stocks (e.g.
  predator-prey). Default `NULL`. Not used: relationships among stocks
  are not modelled, and
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)
  records a warning in the log (see
  [`Log()`](https://msetool.openmse.com/reference/Log.md)) when
  `Relations` is not empty.

- StockTargeting:

  A
  [stocktargeting](https://msetool.openmse.com/reference/stocktargeting-class.md)
  object. Defines fleet-level stock targeting weights and deviations.
  Populated internally. See
  [`StockTargeting()`](https://msetool.openmse.com/reference/StockTargeting.md).

- Interval:

  Numeric scalar or named numeric vector. Management update interval in
  years. Default `1`. A named vector gives a per-MP interval, e.g.
  `c(MP1 = 1, MP2 = 4)`. See
  [`Interval()`](https://msetool.openmse.com/reference/Interval.md).

- MPStartYear:

  Numeric or `NULL`. First calendar year in which MPs are applied.
  Default `NULL`. See
  [`MPStartYear()`](https://msetool.openmse.com/reference/MPStartYear.md).

- InterimAdvice:

  A `data.frame` or `NULL`. Fixed or stochastic TAC/Effort values for
  years before `MPStartYear`. Default `NULL`. See
  [`InterimAdvice()`](https://msetool.openmse.com/reference/InterimAdvice.md)
  for the required columns and how it is applied.

- nReps:

  Positive integer. Number of stochastic replicates used for generating
  management advice. Default `1`. Not used in simulations.

- pStar:

  Numeric in \\\[0, 1\]\\. Percentile applied to stochastic management
  advice. Default `0.5`. Not used in simulations.

- maxF:

  Numeric. Maximum allowable instantaneous fishing mortality. Applies to
  nominal fishing mortality for fish that interact with the fishing
  gear; actual effective F may be lower if some fish are discarded and
  survive. Default `3`.

- Seed:

  Integer. Random number generator seed for reproducibility. All
  stochastic values are derived from `Seed`: those generated when the OM
  is populated (e.g., recruitment deviations, observation and
  implementation error, values sampled from parameter ranges) and the
  random draws made in
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) and
  [`Project()`](https://msetool.openmse.com/reference/Project.md). Each
  simulation has its own random number streams, so simulation `i` is the
  same for any `nSim`. OMs with the same `Seed` share the same random
  draws; use a different `Seed` for each OM to obtain independent draws.
  `Seed` must be set before the OM is populated: values already
  generated are not redrawn when `Seed` is changed. Default `101`.

- Control:

  Named list of optional operating model control settings. Default
  [`list()`](https://rdrr.io/r/base/list.html). See
  [OMControl](https://msetool.openmse.com/reference/OMControl.md) for
  the available settings.

- Misc:

  List. Miscellaneous objects or developer-use components. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- Source:

  Character. References to data sources or documentation. Supports
  Markdown. Default `NULL`.

- x:

  An S4 object with an `OM` slot, for `OM<-`.

- value:

  An [om](https://msetool.openmse.com/reference/om-class.md) object, for
  `OM<-`.

## Value

- `OM()` returns a new
  [om](https://msetool.openmse.com/reference/om-class.md) object when
  `Name` is a character string or `NULL`.

- `OM()` returns `Name@OM` (an
  [om](https://msetool.openmse.com/reference/om-class.md) object) when
  `Name` is an S4 object with an `OM` slot.

## Details

### Pass-Through Access

When `Name` is an S4 object with an `OM` slot, `OM()` returns that slot
directly rather than constructing a new object. This allows a consistent
interface for both construction and retrieval:

    om  <- OM(hist_obj)    # extract from `hist` or `mse`

A list of such objects returns a list of their `OM` slots. Use `OM<-` to
replace the `OM` slot of an object other than a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object.

### Derived Slots

The `Years` slot is not a constructor parameter. It is derived
automatically from `nYear`, `pYear`, `CurrentYear`, and `Seasons` via
[`CalcYears()`](https://msetool.openmse.com/reference/Years.md) and is
read-only. Use
[`Years()`](https://msetool.openmse.com/reference/Years.md) to extract
it from a constructed object.

### Interim Advice

When the historical period ends before MPs should actually start being
applied (e.g. the OM is conditioned on data to 2024 but MPs will not be
implemented until 2028), set `MPStartYear` to the first calendar year
MPs should run. Projection years before `MPStartYear` are "interim"
years: the MP is not called, and advice is instead taken from
`InterimAdvice`. See
[`InterimAdvice()`](https://msetool.openmse.com/reference/InterimAdvice.md)
for how interim years are resolved and the `data.frame` format used to
populate them.

### Sub-Object Slots

`Stock`, `Fleet`, `Obs`, `Imp`, and `Data` each have dedicated
constructor functions that also act as pass-through accessors when
called with an [om](https://msetool.openmse.com/reference/om-class.md)
argument. Replacement is handled by the corresponding replacement
functions in each constructor file:

    Stock(om)  <- Stock("MyStock", ...)
    Fleet(om)  <- list(s1 = list(f1 = Fleet("MyFleet", ...)))
    Obs(om)    <- Obs("MyObs", ...)
    Imp(om)    <- Imp("MyImp", ...)
    Data(om)   <- Data(...)

### Accessing and Assigning Slots

All remaining slots in
[om](https://msetool.openmse.com/reference/om-class.md) objects can be
accessed or assigned using functions matching the slot names, e.g.
`Agency(om)` and `Agency(om) <- "DFO"`. Each accessor also accepts a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object, acting
on its embedded `OM`.

|  |  |
|----|----|
| Slots | Help page |
| `Name`, `Agency`, `Author`, `Email`, `Region`, `Latitude`, `Longitude`, `Sponsor`, `Source`, `Misc` | [Metadata](https://msetool.openmse.com/reference/Metadata.md) |
| `nSim`, `nReps` | [Dimensions](https://msetool.openmse.com/reference/Dimensions.md) |
| `nYear`, `pYear`, `CurrentYear`, `Seasons`, `Years` | [Years](https://msetool.openmse.com/reference/Years.md) |
| `RefSeason`, `RefEffortYears` | [`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md) |
| `DataLag` | [`DataLag()`](https://msetool.openmse.com/reference/DataLag.md) |
| `CatchFrac`, `FleetAllocation` | [`FleetAllocation()`](https://msetool.openmse.com/reference/FleetAllocation.md) |
| `HistoricalWeight`, `SeasonalAllocation` | [`SeasonalAllocation()`](https://msetool.openmse.com/reference/SeasonalAllocation.md) |
| `EffortAllocation` | [`EffortAllocation()`](https://msetool.openmse.com/reference/EffortAllocation.md) |
| `Complexes`, `Relations` | [`Complexes()`](https://msetool.openmse.com/reference/Complexes.md) |
| `Herm` | [`Herm()`](https://msetool.openmse.com/reference/Herm.md) |
| `StockTargeting` | [`StockTargeting()`](https://msetool.openmse.com/reference/StockTargeting.md) |
| `Interval` | [`Interval()`](https://msetool.openmse.com/reference/Interval.md) |
| `MPStartYear` | [`MPStartYear()`](https://msetool.openmse.com/reference/MPStartYear.md) |
| `InterimAdvice` | [`InterimAdvice()`](https://msetool.openmse.com/reference/InterimAdvice.md) |
| `pStar`, `maxF`, `Seed`, `Control` | [OMControl](https://msetool.openmse.com/reference/OMControl.md) |

### Replacing Slots in `hist` and `mse` Objects

Replacement functions called on a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object modify
its embedded `OM`, subject to when the slot is used:

- Metadata (`Name`, `Agency`, `Author`, `Email`, `Region`, `Latitude`,
  `Longitude`, `Sponsor`, `Source`): can be replaced in
  [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), and
  [mse](https://msetool.openmse.com/reference/mse-class.md) objects.

- Settings used in projections (`Control`, `Interval`, `MPStartYear`,
  `InterimAdvice`, `DataLag`, `FleetAllocation`, `SeasonalAllocation`,
  `HistoricalWeight`, `EffortAllocation`, `nReps`, `pStar`): can be
  replaced in [om](https://msetool.openmse.com/reference/om-class.md)
  and [hist](https://msetool.openmse.com/reference/hist-class.md)
  objects, and take effect in the next
  [`Project()`](https://msetool.openmse.com/reference/Project.md).

- All other slots (e.g. `Seed`, `nYear`, `Seasons`, `maxF`, `Complexes`)
  are used to simulate the historical dynamics and can only be replaced
  in [om](https://msetool.openmse.com/reference/om-class.md) objects;
  re-run
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)
  after changing them.

### Replacing the OM

`OM(x) <- value` replaces the `OM` slot of an S4 object that has one
with the [om](https://msetool.openmse.com/reference/om-class.md) object
`value`. The `OM` of a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object cannot
be replaced, because it was used to simulate the dynamics stored in that
object.

## See also

- [om](https://msetool.openmse.com/reference/om-class.md) for the class
  definition.

- [`InterimAdvice()`](https://msetool.openmse.com/reference/InterimAdvice.md)
  for populating interim TAC/Effort.

- [`DataLag()`](https://msetool.openmse.com/reference/DataLag.md) for
  the data-lag applied to the MP's `Data`.

- [`FleetAllocation()`](https://msetool.openmse.com/reference/FleetAllocation.md)
  for splitting a stock/complex TAC among fleets.

- [`SeasonalAllocation()`](https://msetool.openmse.com/reference/SeasonalAllocation.md)
  for splitting a periodic TAC or Effort across seasons.

- [`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md)
  for reference point season handling in seasonal OMs.

- [`EffortAllocation()`](https://msetool.openmse.com/reference/EffortAllocation.md)
  for splitting a scalar absolute Effort recommendation among fleets.

- [`Stock()`](https://msetool.openmse.com/reference/Stock.md),
  [`Fleet()`](https://msetool.openmse.com/reference/Fleet.md),
  [`Obs()`](https://msetool.openmse.com/reference/Obs.md),
  [`Imp()`](https://msetool.openmse.com/reference/Imp.md),
  [`Data()`](https://msetool.openmse.com/reference/Data.md) for
  sub-object constructors and their pass-through accessors.

- [`Years()`](https://msetool.openmse.com/reference/Years.md),
  [`CalcYears()`](https://msetool.openmse.com/reference/Years.md) for
  the derived time-step vector.

- [`StockTargeting()`](https://msetool.openmse.com/reference/StockTargeting.md)
  for the stock targeting sub-object.

- [`Log()`](https://msetool.openmse.com/reference/Log.md) for accessing
  runtime diagnostics.

- [`PopulateOM()`](https://msetool.openmse.com/reference/PopulateOM.md),
  [`runMSE()`](https://msetool.openmse.com/reference/runMSE.md) for
  downstream use of the operating model.

- [`ConvertOM()`](https://msetool.openmse.com/reference/ConvertOM.md),
  [`ConvertMOM()`](https://msetool.openmse.com/reference/ConvertMOM.md)
  for converting legacy objects.

openMSE Technical Manual: [The Operating Model: Classes and
Components](https://docs.openmse.com/overview-objects.html), [Populating
an Operating Model](https://docs.openmse.com/concept-populate.html)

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
[`OMControl`](https://msetool.openmse.com/reference/OMControl.md),
[`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md),
[`SeasonalSpatialOM`](https://msetool.openmse.com/reference/SeasonalSpatialOM.md),
[`SingleStockOM`](https://msetool.openmse.com/reference/SingleStockOM.md),
[`StockTargeting()`](https://msetool.openmse.com/reference/StockTargeting.md),
[`TwoFleetOM`](https://msetool.openmse.com/reference/TwoFleetOM.md),
[`om-class`](https://msetool.openmse.com/reference/om-class.md),
[`stocktransition-class`](https://msetool.openmse.com/reference/stocktransition-class.md)

## Examples

``` r
om <- OM()
Agency(om)
#> [1] ""
Agency(om) <- "DFO"

nSim(om)
#> [1] 48
nSim(om) <- 100

Years(om)
#>  [1] 2007 2008 2009 2010 2011 2012 2013 2014 2015 2016 2017 2018 2019 2020 2021
#> [16] 2022 2023 2024 2025 2026 2027 2028 2029 2030 2031 2032 2033 2034 2035 2036
#> [31] 2037 2038 2039 2040 2041 2042 2043 2044 2045 2046 2047 2048 2049 2050 2051
#> [46] 2052 2053 2054 2055 2056
```
