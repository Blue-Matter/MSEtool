# Catchability Constructor and Accessors

Construct and manipulate a
[catchability](https://msetool.openmse.com/reference/catchability-class.md)
object defining fishing gear or vessel efficiency for a
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) object.

## Usage

``` r
Catchability(Efficiency = NULL, qCV = NULL, qInc = NULL, Misc = list())

Catchability(x) <- value

Efficiency(x)

Efficiency(x) <- value

qCV(x)

qCV(x) <- value

qInc(x)

qInc(x) <- value
```

## Arguments

- Efficiency:

  Numeric, array, or `NULL`. Gear or vessel catchability coefficient
  (`q`) relating fishing effort to fishing mortality (encounters, see
  [`Interactions()`](https://msetool.openmse.com/reference/catch_timeseries.md)).
  Accepted forms:

  - `NULL` (default): creates an empty
    [catchability](https://msetool.openmse.com/reference/catchability-class.md)
    object.
    [`PopulateCatchability()`](https://msetool.openmse.com/reference/PopulateCatchability.md)
    initialises `Efficiency` to 1 across all simulations and years.

  - Scalar numeric (e.g. `0.01`): constant efficiency applied across all
    simulations and years.

  - Numeric array with dimensions `Sim x Year` and named dimnames. The
    `Sim` dimension may be length 1 (replicated internally) or match
    `nSim`. The `Year` dimension may be length 1 or span a subset of
    years;
    [`PopulateCatchability()`](https://msetool.openmse.com/reference/PopulateCatchability.md)
    extends it to cover all historical and projected years.

  When the stock has a `Depletion@Final` target, the level of
  `Efficiency` is calibrated to that target (and, with more than one
  fleet, to
  [`CatchFrac()`](https://msetool.openmse.com/reference/FleetAllocation.md));
  only its pattern over years is kept. Use a `CatchFrac` of 0 for a
  fleet that does not catch the stock.

  An object that contains `Catchability` objects returns them; see
  *Pass-Through Access*.

- qCV:

  Numeric or `NULL`. Coefficient of variation for lognormal stochastic
  variation in catchability. Applied to projected years only (see
  Details). Default `NULL`. Included primarily for backwards
  compatibility; users may find it simpler to supply a fully specified
  `Efficiency` array directly.

- qInc:

  Numeric or `NULL`. Annual percentage increase in catchability (e.g.
  `2` = 2% per year; negative values indicate declining efficiency).
  Applied to projected years only (see Details). Default `NULL`.
  Included primarily for backwards compatibility; users may find it
  simpler to supply a fully specified `Efficiency` array directly.

- Misc:

  List. Miscellaneous additional inputs. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- x:

  A
  [catchability](https://msetool.openmse.com/reference/catchability-class.md)
  object for accessor and replacement functions, or an
  [indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
  object for `Efficiency()`, `qInc()`, and their replacement forms. For
  `Catchability<-`, an object that contains `Catchability` objects (see
  *Pass-Through Access*).

- value:

  The replacement value for the corresponding slot. For
  `Catchability<-`, a
  [catchability](https://msetool.openmse.com/reference/catchability-class.md)
  object, or a list of them named by fleet or by stock and fleet (see
  *Pass-Through Access*).

## Value

- `Catchability()` returns a
  [catchability](https://msetool.openmse.com/reference/catchability-class.md)
  object. If `Efficiency` contains `Catchability` objects, returns them
  (see *Pass-Through Access*).

- `Catchability<-` returns `x` with the `Catchability` slot replaced by
  `value`.

- `Efficiency()`, `qCV()`, `qInc()` return the corresponding slot from
  the
  [catchability](https://msetool.openmse.com/reference/catchability-class.md)
  object `x`. `qInc()` also accepts an
  [indicesobs](https://msetool.openmse.com/reference/indicesobs-class.md)
  object.

- Their replacement forms return `x` with the corresponding slot
  updated.

## Details

A
[catchability](https://msetool.openmse.com/reference/catchability-class.md)
object defines the efficiency with which a fleet converts fishing effort
into fishing mortality (encounters/interactions, see
[`Interactions()`](https://msetool.openmse.com/reference/catch_timeseries.md)).

A constant scalar is sufficient for most applications; time-varying or
simulation-varying efficiency can be specified via a full `Sim x Year`
array.

### Efficiency Array Format

When supplied as a scalar, `Efficiency` is wrapped internally into a
`1 x 1` array and replicated across all simulations and years during
[`PopulateCatchability()`](https://msetool.openmse.com/reference/PopulateCatchability.md),
producing constant efficiency. When supplied as an array, the `Sim`
dimension may be length 1 or match `nSim`, and the `Year` dimension is
extended to cover all historical and projected years if it does not
already do so.

When `Efficiency` is `NULL`,
[`PopulateCatchability()`](https://msetool.openmse.com/reference/PopulateCatchability.md)
initialises it to 1 across all simulations and years, equivalent to
supplying `Efficiency = 1`.

### Projected-Year Adjustments: `qInc` and `qCV`

`qInc` and `qCV` modify efficiency in projected years only and have no
effect on historical years.

`qInc` specifies a percentage annual increase compounded over projection
years: efficiency in projection time step `t` is scaled by
`(1 + qInc / 100)^(t - t_H)`, where `t - t_H` is the time in years since
the last historical time step (a fraction of a year for each season of a
seasonal model). Negative values model declining gear efficiency over
the projection period.

`qCV` introduces lognormal inter-annual variation in efficiency during
projection years. Each projected year's efficiency is multiplied by a
mean-1 lognormal deviate with the specified coefficient of variation.

Both parameters are included primarily for backwards compatibility. For
most applications, supplying a fully specified `Efficiency` array gives
more direct control over time-varying catchability across both
historical and projected periods.

### Attaching to a Fleet

A
[catchability](https://msetool.openmse.com/reference/catchability-class.md)
object can be attached to a
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) with
`Catchability(Fleet) <- MyCatchability` and retrieved with
`Catchability(Fleet)`.

## Pass-Through Access

When `Efficiency` is an object that contains `Catchability` objects,
`Catchability()` returns them instead of constructing a new object:

- a [fleet](https://msetool.openmse.com/reference/fleet-class.md)
  object: its `Catchability` slot.

- an [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object: a
  list by stock of lists by fleet, with the `Catchability` slot of each
  fleet. A list of
  [fleet](https://msetool.openmse.com/reference/fleet-class.md) objects,
  or a list of them by stock, returns a list with the same structure.

`Catchability(x) <- value` replaces the slot of a
[fleet](https://msetool.openmse.com/reference/fleet-class.md) or
[om](https://msetool.openmse.com/reference/om-class.md) object or of
each object in a list of them. For an
[om](https://msetool.openmse.com/reference/om-class.md) object, `value`
is a single object when the OM has one stock and one fleet, a list named
by fleet (see
[`FleetNames()`](https://msetool.openmse.com/reference/Names.md)) when
it has one stock and several fleets, and a list named by stock (see
[`StockNames()`](https://msetool.openmse.com/reference/Names.md)) of
lists named by fleet when it has several stocks. The slot cannot be
replaced in a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object,
because it was used to simulate the historical dynamics.

## See also

- [catchability](https://msetool.openmse.com/reference/catchability-class.md)
  for the class definition and slot-level documentation.

- [`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) for the
  enclosing fleet constructor.

- [`Effort()`](https://msetool.openmse.com/reference/Effort.md) for the
  effort object that is scaled by efficiency to produce fishing
  mortality.

- [`PopulateCatchability()`](https://msetool.openmse.com/reference/PopulateCatchability.md)
  for how efficiency arrays are extended and stochastic adjustments are
  applied.

openMSE Technical Manual: [Fishing
Mortality](https://docs.openmse.com/tech-historical.html#sec-tech-historical-f)

Other fleet:
[`Bioeconomic()`](https://msetool.openmse.com/reference/Bioeconomic.md),
[`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md),
[`Effort()`](https://msetool.openmse.com/reference/Effort.md),
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md),
[`Retention()`](https://msetool.openmse.com/reference/Retention.md),
[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md),
[`bioeconomic-class`](https://msetool.openmse.com/reference/bioeconomic-class.md),
[`catchability-class`](https://msetool.openmse.com/reference/catchability-class.md),
[`discardmortality-class`](https://msetool.openmse.com/reference/discardmortality-class.md),
[`effort-class`](https://msetool.openmse.com/reference/effort-class.md),
[`fleet-class`](https://msetool.openmse.com/reference/fleet-class.md),
[`retention-class`](https://msetool.openmse.com/reference/retention-class.md),
[`selectivity-class`](https://msetool.openmse.com/reference/selectivity-class.md)

## Examples

``` r
## ---- Empty Catchability object ----
# An empty Catchability object is created by default when constructing a Fleet.
# PopulateCatchability() initialises Efficiency to 1 across all simulations
# and years when the Efficiency slot is NULL.
cq <- Catchability()
cq
#> 
#> ── A  `?MSEtool::catchability-class()` Object ──
#> 
#> `Efficiency`: not specified
#> `qCV`: not specified
#> `qInc`: not specified

## ---- Constant efficiency (scalar) ----
# A scalar is the most common form. It is treated as constant across all
# simulations and years: equivalent to supplying a full nSim x nYear array
# of that value.
hist_years <- 2000:2024
proj_years <- 2025:2034
nSim       <- 48

pop <- function(cq, ...) {
  Populate(cq, nSim = nSim, HistYears = hist_years, ProjYears = proj_years, ...)
}

cq_scalar <- Catchability(Efficiency = 0.01)
Efficiency(pop(cq_scalar))
#>    Year
#> Sim 2000 2001 2002 2003 2004 2005 2006 2007 2008 2009 2010 2011 2012 2013 2014
#>   1 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>    Year
#> Sim 2015 2016 2017 2018 2019 2020 2021 2022 2023 2024 2025 2026 2027 2028 2029
#>   1 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>    Year
#> Sim 2030 2031 2032 2033 2034
#>   1 0.01 0.01 0.01 0.01 0.01

## ---- Time-varying efficiency (array) ----
# A Sim x Year array allows efficiency to vary across years and simulations.
# Here efficiency increases linearly from 0.005 to 0.02 over the historical
# period (one row, replicated across simulations internally).
eff_array <- array(
  seq(0.005, 0.02, length.out = length(hist_years)),
  dim      = c(1, length(hist_years)),
  dimnames = list(Sim = 1, Year = hist_years)
)
cq_array <- Catchability(Efficiency = eff_array)
Efficiency(pop(cq_array))
#>    Year
#> Sim  2000     2001    2002     2003   2004     2005    2006     2007 2008
#>   1 0.005 0.005625 0.00625 0.006875 0.0075 0.008125 0.00875 0.009375 0.01
#>    Year
#> Sim     2009    2010     2011   2012     2013    2014     2015  2016     2017
#>   1 0.010625 0.01125 0.011875 0.0125 0.013125 0.01375 0.014375 0.015 0.015625
#>    Year
#> Sim    2018     2019   2020     2021    2022     2023 2024 2025 2026 2027 2028
#>   1 0.01625 0.016875 0.0175 0.018125 0.01875 0.019375 0.02 0.02 0.02 0.02 0.02
#>    Year
#> Sim 2029 2030 2031 2032 2033 2034
#>   1 0.02 0.02 0.02 0.02 0.02 0.02

## ---- Projected-year trend with qInc ----
# qInc applies a compounded annual percentage change to efficiency in
# projected years only. Historical efficiency is unaffected.
# Here a 2% annual increase is applied: efficiency in projection year t
# is scaled by (1 + 2/100)^t relative to the terminal historical value.
# Negative values model declining efficiency (e.g. gear deterioration).
cq_inc <- Catchability(Efficiency = 0.01, qInc = 2)
Efficiency(pop(cq_inc))  # efficiency rises in proj_years; hist_years unchanged
#>    Year
#> Sim 2000 2001 2002 2003 2004 2005 2006 2007 2008 2009 2010 2011 2012 2013 2014
#>   1 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>    Year
#> Sim 2015 2016 2017 2018 2019 2020 2021 2022 2023 2024   2025     2026
#>   1 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.0102 0.010404
#>    Year
#> Sim       2027       2028       2029       2030       2031       2032
#>   1 0.01061208 0.01082432 0.01104081 0.01126162 0.01148686 0.01171659
#>    Year
#> Sim       2033       2034
#>   1 0.01195093 0.01218994

## ---- Projected-year stochasticity with qCV ----
# qCV introduces lognormal inter-annual variation in efficiency during
# projected years only, via a mean-1 lognormal deviate with the specified
# coefficient of variation. Historical efficiency is unaffected.
# For most applications, a fully specified Efficiency array gives more
# direct control than using qInc or qCV. The two can also be combined.
cq_cv <- Catchability(Efficiency = 0.01, qCV = 0.1)
Efficiency(pop(cq_cv, seed = 42))  # stochastic in proj_years; hist_years constant
#>     Year
#> Sim  2000 2001 2002 2003 2004 2005 2006 2007 2008 2009 2010 2011 2012 2013 2014
#>   1  0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   2  0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   3  0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   4  0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   5  0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   6  0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   7  0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   8  0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   9  0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   10 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   11 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   12 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   13 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   14 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   15 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   16 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   17 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   18 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   19 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   20 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   21 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   22 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   23 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   24 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   25 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   26 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   27 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   28 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   29 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   30 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   31 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   32 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   33 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   34 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   35 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   36 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   37 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   38 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   39 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   40 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   41 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   42 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   43 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   44 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   45 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   46 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   47 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>   48 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01
#>     Year
#> Sim  2015 2016 2017 2018 2019 2020 2021 2022 2023 2024        2025        2026
#>   1  0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.010013290 0.008948173
#>   2  0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.011944359 0.008774275
#>   3  0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.010844994 0.010642204
#>   4  0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.009753468 0.007667571
#>   5  0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.009627451 0.010848256
#>   6  0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.011009653 0.009777330
#>   7  0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.009053339 0.010300400
#>   8  0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.009910868 0.009138642
#>   9  0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.009042394 0.011216116
#>   10 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.009683302 0.009327642
#>   11 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.008681154 0.011440133
#>   12 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.009415948 0.010470301
#>   13 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.010540824 0.008784509
#>   14 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.010302482 0.011568684
#>   15 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.009237586 0.011016244
#>   16 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.009554879 0.011506435
#>   17 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.011084663 0.010909286
#>   18 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.009682422 0.010559594
#>   19 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.008628767 0.011661394
#>   20 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.008481480 0.009280418
#>   21 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.009258040 0.012170426
#>   22 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.008908774 0.007957733
#>   23 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.010009540 0.011652739
#>   24 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.010337680 0.008966807
#>   25 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.010675503 0.012342542
#>   26 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.011537109 0.009599663
#>   27 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.011953434 0.008647227
#>   28 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.009162073 0.011878536
#>   29 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.009451377 0.011309490
#>   30 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.008895072 0.012533654
#>   31 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.008534426 0.008178252
#>   32 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.010656291 0.010540822
#>   33 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.011384782 0.008690832
#>   34 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.010743783 0.011212940
#>   35 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.012882449 0.009429518
#>   36 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.010805725 0.010920884
#>   37 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.009139998 0.010111245
#>   38 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.009766044 0.009533132
#>   39 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.011459165 0.010298321
#>   40 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.009727507 0.009592117
#>   41 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.012382942 0.010060812
#>   42 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.009849553 0.011353290
#>   43 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.010682986 0.008949663
#>   44 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.010023002 0.009170216
#>   45 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.009691276 0.008945601
#>   46 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.008906236 0.008538446
#>   47 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.009265221 0.011606198
#>   48 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.01 0.011319215 0.010724628
#>     Year
#> Sim         2027        2028        2029        2030        2031        2032
#>   1  0.009809116 0.010140014 0.008098869 0.009052055 0.009984826 0.007837614
#>   2  0.009620693 0.009631502 0.009727955 0.008951478 0.010206093 0.010136038
#>   3  0.009990439 0.011961470 0.009600168 0.009435684 0.008676009 0.007918718
#>   4  0.011594536 0.009299989 0.009366730 0.008993042 0.009668224 0.010503484
#>   5  0.010234167 0.008411120 0.009328792 0.010795827 0.010281832 0.008336659
#>   6  0.010663309 0.010296401 0.009288903 0.009002112 0.009340558 0.011515608
#>   7  0.009458363 0.009451302 0.008447355 0.009769863 0.009857413 0.009989769
#>   8  0.009968875 0.010410955 0.011279080 0.009645009 0.008861308 0.009493415
#>   9  0.010727536 0.009029026 0.009387938 0.009497691 0.010122607 0.009854035
#>   10 0.011738633 0.009440340 0.008956144 0.011452071 0.011110162 0.010400923
#>   11 0.011252978 0.009707605 0.009868560 0.009703234 0.010184636 0.008780836
#>   12 0.010180927 0.008866171 0.010508966 0.009720554 0.009641869 0.009880967
#>   13 0.012659377 0.007945967 0.009706834 0.010804748 0.010318380 0.010706346
#>   14 0.007825628 0.009733153 0.010990669 0.010253430 0.009137766 0.010361813
#>   15 0.009481823 0.011092986 0.009382929 0.009945123 0.011448932 0.010240525
#>   16 0.010884951 0.009603216 0.009884511 0.013079097 0.010659522 0.009733725
#>   17 0.010961277 0.008966383 0.010181430 0.008917613 0.008051931 0.008823584
#>   18 0.009432943 0.008919694 0.011273854 0.009413549 0.009552189 0.011267225
#>   19 0.009208515 0.012545332 0.010199015 0.009752380 0.010057247 0.009085575
#>   20 0.008600479 0.010023237 0.009963457 0.010254383 0.012278043 0.011160324
#>   21 0.010575520 0.011565243 0.010456617 0.010794279 0.009514982 0.011058400
#>   22 0.009674886 0.010621153 0.008858851 0.010275133 0.009105534 0.010813204
#>   23 0.008688870 0.008764465 0.013701869 0.010057840 0.009186740 0.008284442
#>   24 0.009564071 0.010348440 0.010688598 0.009968997 0.010608357 0.010925434
#>   25 0.010673787 0.010874322 0.011449127 0.008872407 0.009172981 0.012593306
#>   26 0.009259623 0.011918788 0.010321693 0.010790254 0.009012244 0.011836978
#>   27 0.010778445 0.008222321 0.009896211 0.008966792 0.009633609 0.010507580
#>   28 0.010958462 0.009401647 0.011188191 0.009922534 0.010019387 0.008428316
#>   29 0.008905613 0.009595750 0.008001113 0.007534776 0.010006761 0.010051661
#>   30 0.009644484 0.010514623 0.010682822 0.010450503 0.009414265 0.008833814
#>   31 0.009249381 0.010237949 0.009048054 0.010284425 0.009396523 0.010671592
#>   32 0.010600934 0.010798082 0.011591579 0.010111913 0.010220902 0.009105758
#>   33 0.008434402 0.010370755 0.010621164 0.010994583 0.009572166 0.010845935
#>   34 0.011319645 0.009534200 0.009305132 0.009396388 0.009801363 0.009910096
#>   35 0.011181629 0.011352711 0.010812065 0.009962090 0.011404588 0.008519457
#>   36 0.009824362 0.007795589 0.008473925 0.010998608 0.010386932 0.009593828
#>   37 0.009923150 0.008787088 0.010294327 0.010751635 0.010104022 0.010637388
#>   38 0.010535599 0.009936568 0.009883817 0.008692504 0.008990683 0.009472441
#>   39 0.010779785 0.008960253 0.011168569 0.009887711 0.008954930 0.009381431
#>   40 0.008678065 0.009346138 0.010636232 0.008327104 0.008458358 0.010399590
#>   41 0.010051259 0.010240951 0.009948770 0.009526753 0.010823630 0.008876032
#>   42 0.012104835 0.010957071 0.010804358 0.009038774 0.009331991 0.010325625
#>   43 0.010667378 0.010209797 0.010106716 0.009849223 0.009685079 0.009119974
#>   44 0.008786079 0.010778406 0.010893073 0.011245267 0.010762682 0.009507381
#>   45 0.009273514 0.009764300 0.009552089 0.012058211 0.010737036 0.009530771
#>   46 0.009899694 0.008954194 0.009532629 0.008966139 0.008998425 0.010512910
#>   47 0.010332104 0.010160323 0.010262305 0.011096032 0.009698906 0.009657896
#>   48 0.010403721 0.011850967 0.009252841 0.008264004 0.010939837 0.009242725
#>     Year
#> Sim         2033        2034
#>   1  0.009461084 0.009636992
#>   2  0.009233513 0.008922074
#>   3  0.010777886 0.008169745
#>   4  0.009287165 0.010086933
#>   5  0.008218658 0.012618131
#>   6  0.011258493 0.009976724
#>   7  0.009162894 0.010342294
#>   8  0.010715982 0.008239250
#>   9  0.009392732 0.010733212
#>   10 0.009810278 0.011213811
#>   11 0.009535313 0.010476572
#>   12 0.009309373 0.009748188
#>   13 0.009507353 0.010024823
#>   14 0.009806257 0.009805157
#>   15 0.009816169 0.009341013
#>   16 0.011262671 0.009641995
#>   17 0.010967840 0.009296464
#>   18 0.008816890 0.011278522
#>   19 0.008934014 0.011967540
#>   20 0.009808494 0.010711649
#>   21 0.009718499 0.008769323
#>   22 0.010875386 0.011542730
#>   23 0.008683278 0.010264911
#>   24 0.009292438 0.009109970
#>   25 0.009600537 0.010576171
#>   26 0.009850784 0.010712396
#>   27 0.010330406 0.009765082
#>   28 0.010393179 0.008370018
#>   29 0.009494254 0.009432345
#>   30 0.009578164 0.010800462
#>   31 0.009547350 0.009748693
#>   32 0.009988086 0.009522548
#>   33 0.011439321 0.010617227
#>   34 0.009283362 0.007215552
#>   35 0.010733043 0.010284384
#>   36 0.009886445 0.010189617
#>   37 0.009144324 0.010312681
#>   38 0.008644147 0.010777107
#>   39 0.009764796 0.008717093
#>   40 0.009799874 0.011404454
#>   41 0.009503793 0.010117325
#>   42 0.009754514 0.009696246
#>   43 0.011111091 0.010617772
#>   44 0.010860747 0.011325028
#>   45 0.009676186 0.010863838
#>   46 0.008471609 0.011457834
#>   47 0.011610143 0.009792582
#>   48 0.011362106 0.009037220

## ---- Accessor and replacement functions ----
cq <- Catchability(Efficiency = 0.01, qCV = 0.1, qInc = 1)

Efficiency(cq)
#> [1] 0.01
qCV(cq)
#> [1] 0.1
qInc(cq)
#> [1] 1

Efficiency(cq) <- 0.02
qInc(cq)       <- -1   # declining efficiency in projection

## ---- Attaching to a Fleet object ----
f <- Fleet(Name = "Trawl")
Catchability(f) <- Catchability(Efficiency = 0.01)
f |> Catchability() |> Efficiency()
#> [1] 0.01
```
