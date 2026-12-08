# Effort Constructor and Accessors

Construct and manipulate an
[effort](https://msetool.openmse.com/reference/effort-class.md) object
defining historical fishing effort and spatial structure for a
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) object.

## Usage

``` r
Effort(
  Effort = NULL,
  Units = NULL,
  Distribution = NULL,
  Targeting = NULL,
  ReleaseValue = NULL,
  Maximum = NULL,
  Mode = NULL,
  TripsScalar = NULL,
  AnglerPerTrip = NULL,
  Theta = NULL,
  StockTargetingLambda = NULL,
  Misc = list(),
  df = TRUE
)

Effort(x) <- value

Distribution(x)

Distribution(x) <- value

Targeting(x)

Targeting(x) <- value

ReleaseValue(x)

ReleaseValue(x) <- value

Maximum(x)

Maximum(x) <- value

Mode(x)

Mode(x) <- value

TripsScalar(x)

TripsScalar(x) <- value

AnglerPerTrip(x)

AnglerPerTrip(x) <- value

Theta(x)

Theta(x) <- value

StockTargetingLambda(x)

StockTargetingLambda(x) <- value
```

## Arguments

- Effort:

  Numeric array, data frame, or `NULL`. Historical fishing effort.
  Accepted forms:

  - `NULL` (default): creates an empty
    [effort](https://msetool.openmse.com/reference/effort-class.md)
    object; no effort is populated by
    [`PopulateEffort()`](https://msetool.openmse.com/reference/PopulateEffort.md).

  - Numeric array with dimensions `Sim x Year` and named dimnames. The
    `Year` dimension must match the historical years of the OM.

  - Data frame in the format required by
    [`GenHistEffort()`](https://msetool.openmse.com/reference/GenHistEffort.md);
    a stochastic `Sim x Year` array is generated automatically during
    population.

  If `Effort` is a
  [fleet](https://msetool.openmse.com/reference/fleet-class.md),
  [effort](https://msetool.openmse.com/reference/effort-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md),
  [obs](https://msetool.openmse.com/reference/obs-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object, the
  `Effort` slot of that object is extracted and returned (see Details).

- Units:

  Character or `NULL`. Units of fishing effort (e.g., `"hours"`,
  `"trips"`). Default `NULL`. Note that effort is converted to fishing
  mortality via gear efficiency (`q`) defined in the associated
  [catchability](https://msetool.openmse.com/reference/catchability-class.md)
  object. When `Units = "trips"` the effort array is already on the
  absolute trips scale and `TripsScalar` is ignored by bag-limit
  management procedures.

- Distribution:

  Numeric array or `NULL`. Fraction of total effort allocated to each
  spatial area. Used only for spatial models (`nArea > 1`). Must have
  dimensions `Sim x Year x Area` with named dimnames, and values must
  sum to 1 over the `Area` dimension within each simulation and year.
  The `Sim` and `Year` dimensions may each be length 1 (replicated
  internally) or match `nSim` and the historical years respectively.
  Default `NULL`; if not specified,
  [`PopulateEffort()`](https://msetool.openmse.com/reference/PopulateEffort.md)
  initialises all cells to `NA` and the internal spatial allocation
  algorithm fills them (see Details). Any cells set to a non-`NA`
  numeric value are treated as fixed overrides and are not modified by
  the algorithm.

- Targeting:

  Numeric, numeric array, or `NULL`. Spatial targeting exponent
  (`lambda >= 0`). A scalar, a length-2 vector of uniform bounds sampled
  per simulation (one value per simulation when `nSim = 2`), a
  length-`nSim` vector, or an array with dimensions `Sim x Year`. The
  `Sim` dimension may be length 1 or match `nSim`. The `Year` dimension
  must be length 1, match the historical years, or have named `Year`
  dimnames. Default `NULL`; a value of `1` (effort follows exploitable
  biomass) is applied during
  [`PopulateEffort()`](https://msetool.openmse.com/reference/PopulateEffort.md).
  See the Spatial Effort Allocation section.

- ReleaseValue:

  Numeric, numeric array, or `NULL`. Value of a unit of released catch
  relative to a unit of retained catch when the fleet chooses where to
  fish. Accepts the same forms as `Targeting`. `0` (the default when
  `NULL`) means only retained catch attracts effort, as for a commercial
  fleet; `1` means released and retained catch attract effort equally,
  as for a catch-and-release recreational fleet. A fleet that retains
  nothing in any area is always attracted by the biomass it selects.

- Maximum:

  Numeric, numeric array, or `NULL`. Maximum allowable effort in
  projections, in the units of `Effort`. A scalar, or an array with
  dimensions `Sim x Year` and named dimnames; the `Sim` dimension may be
  length 1 or `nSim`, and the `Year` dimension length 1 or the full
  model time series. `NA` imposes no maximum. Effort set from effort
  advice or solved to catch a TAC never exceeds it; a fleet that cannot
  catch its TAC fishes at `Maximum`, or, where `Maximum` is `NULL` or
  `NA`, at the effort where the fishing mortality cap (`OM@maxF`) is
  reached. A fleet that fishes several stocks must have the same
  `Maximum` for each. Default `NULL`.

- Mode:

  Character or `NULL`. How effort in an area becomes fishing mortality.
  `"Density"` (default): fishing mortality in an area is proportional to
  effort per unit area (effort share divided by `Spatial@RelativeSize`),
  so effort spread evenly over space gives the same fishing mortality in
  every area. `"Biomass"`: each area is a discrete fishing ground and
  fishing mortality is proportional to the effort share in that area,
  regardless of its size. See the Spatial Effort Allocation section.

- TripsScalar:

  Numeric array or `NULL`. Time-varying scalar \\\alpha_f(t)\\
  converting the effort index to absolute angler trip counts via
  \\T_f(t) = \alpha_f(t) \cdot E_f(t)\\. Must have dimensions
  `Sim x Year` with named dimnames. The `Sim` dimension may be length 1
  (replicated internally). The `Year` dimension may be length 1
  (replicated internally) or span the full model time series; values for
  projection years beyond the historical period are typically held
  constant at the last historical value or extended by the analyst prior
  to use. Default `NULL`. Required by bag-limit management procedures
  when `Units != "trips"`. Ignored when `Units = "trips"`. See Details.

- AnglerPerTrip:

  Numeric array or `NULL`. Mean number of anglers per trip. Must have
  dimensions `Sim x Year` with named dimnames. The `Sim` dimension may
  be length 1 (replicated internally). The `Year` dimension may be
  length 1 (replicated internally) if the value does not vary over time,
  or span the full model time series if it does. Used by bag-limit
  management procedures to scale a per-angler bag limit to a fleet-level
  retention cap. Default `NULL`. See Details.

- Theta:

  Numeric, numeric array, or `NULL`. Overdispersion parameter \\\theta\\
  of the negative binomial within-trip catch distribution. Accepted
  forms:

  - `NULL` (default): `Theta` is not populated; bag-limit management
    procedures will error if `Theta` is required and not supplied.

  - Scalar numeric (e.g. `1.2`): constant overdispersion applied across
    all simulations and years.

  - Numeric vector length 2. Treated as lower and upper bounds of a
    uniform distribution, sampled once per simulation and held constant
    across years. When `nSim = 2`, it is one value per simulation
    instead.

  - Numeric vector length `nSim`. One value per simulation, held
    constant across years.

  - Numeric array with dimensions `Sim x Year` and named dimnames, for
    `Theta` that varies over time. The `Sim` dimension may be length 1
    (replicated internally). The `Year` dimension may be length 1
    (replicated internally) or span the full model time series.

  In every form other than a full `Sim x Year` array, the resolved value
  is stored with a `Year` dimension of length 1, named with the first
  historical year, and is replicated across all historical and
  projection years during
  [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md).

- StockTargetingLambda:

  Numeric, numeric array, or `NULL`. Multiplier on this fleet's
  resistance to changing its stock-targeting mix when solving for effort
  against multiple stock complexes. Accepts the same forms as `Theta`
  (scalar, `Sim x 1`, or `Sim x Year`).

  `NULL` (default) is equivalent to `1` and leaves the internally
  derived resistance unchanged. `0` removes the resistance entirely,
  letting the fleet reallocate its targeting freely. Values above `1`
  make the fleet hold its existing mix more strongly, approaching a
  fixed mix by around `100`. Only consulted for multi-complex operating
  models; ignored otherwise. See the Stock Targeting Resistance section
  below.

- Misc:

  List. Miscellaneous additional inputs. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- df:

  Logical. Only used when `Effort` is a
  [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object. If
  `TRUE` (default), a tidy `data.frame` is returned. If `FALSE`, the raw
  `Effort` array is returned.

- x:

  An [effort](https://msetool.openmse.com/reference/effort-class.md)
  object for accessor and replacement functions.

- value:

  The replacement value for the corresponding slot.

## Value

- `Effort()` returns an
  [effort](https://msetool.openmse.com/reference/effort-class.md)
  object. If `Effort` is a
  [fleet](https://msetool.openmse.com/reference/fleet-class.md),
  [effort](https://msetool.openmse.com/reference/effort-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md),
  [obs](https://msetool.openmse.com/reference/obs-class.md),
  [data](https://msetool.openmse.com/reference/data-class.md),
  [advicedata](https://msetool.openmse.com/reference/advicedata-class.md),
  or [mse](https://msetool.openmse.com/reference/mse-class.md) object,
  the `Effort` slot of that object is returned (as a `data.frame` or
  array for [hist](https://msetool.openmse.com/reference/hist-class.md)
  and [mse](https://msetool.openmse.com/reference/mse-class.md)
  depending on `df`).

- `Effort<-` returns `x` with the `Effort` slot replaced by `value`.

- `Distribution()`, `Targeting()`, `ReleaseValue()`, `Maximum()`,
  `Mode()`, `TripsScalar()`, `AnglerPerTrip()`, `Theta()`,
  `StockTargetingLambda()` return the corresponding slot from the
  [effort](https://msetool.openmse.com/reference/effort-class.md) object
  `x`.

- Their replacement forms return `x` with the corresponding slot
  updated.

## Details

An [effort](https://msetool.openmse.com/reference/effort-class.md)
object defines total fleet fishing activity prior to spatial allocation.
Effort is converted to fishing mortality via gear efficiency (`q`) in
the associated
[catchability](https://msetool.openmse.com/reference/catchability-class.md)
object.

### Effort Array Format

When supplied as a numeric array, `Effort` must have dimensions
`Sim x Year` with named dimnames. The `Sim` dimension may be length 1
(replicated internally by
[`PopulateEffort()`](https://msetool.openmse.com/reference/PopulateEffort.md)).
The `Year` dimension must match the historical years of the OM exactly.

When supplied as a data frame, the format must meet the requirements of
[`GenHistEffort()`](https://msetool.openmse.com/reference/GenHistEffort.md),
which generates a stochastic `Sim x Year` array during population. The
`Units` slot is set to `"unitless"` automatically in this case.

### Spatial Distribution

`Distribution` is only used for spatial models (`nArea > 1`). It must
sum to 1 over the `Area` dimension within each simulation and year. The
`Sim` and `Year` dimensions may be length 1 (replicated internally).
When not specified (default),
[`PopulateEffort()`](https://msetool.openmse.com/reference/PopulateEffort.md)
initialises all cells to `NA`.

In [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) and
[`Project()`](https://msetool.openmse.com/reference/Project.md), the
spatial allocation algorithm only fills cells that remain `NA`; any
non-`NA` values supplied in `Distribution` are left unchanged and act as
fixed overrides for those simulation-year-area combinations.

### Spatial Effort Allocation

When `Distribution` cells are `NA`, effort is allocated across the open
areas at each time step as

\$\$D\_{f,k} \propto w_k \\ u\_{f,k}^{\lambda_f}\$\$

where \\\lambda_f\\ is `Targeting`, \\w_k\\ is the relative area size
(`Spatial@RelativeSize`) for `Mode = "Density"` and 1 for
`Mode = "Biomass"`, and \\u\_{f,k}\\ is the expected catch per unit of
effort intensity in area \\k\\:

\$\$u\_{f,k} = \frac{1}{w_k} \sum\_{s} q\_{s,f} \sum_a N\_{a,k}
v\_{a,f,k} \left\[ r\_{a,f,k} W^{\mathrm{ret}}\_{a,f} + \omega_f (1 -
r\_{a,f,k}) W^{\mathrm{sel}}\_{a,f} \right\] h(F\_{s,k})\$\$

with selectivity \\v\\, retention \\r\\, `ReleaseValue` \\\omega_f\\,
and depletion discount \\h(F) = (1 - e^{-F}) / F\\, the mean fraction of
the biomass available over the time step. \\F\_{s,k}\\ is the total
apical fishing mortality on stock \\s\\ in area \\k\\ from all fleets in
the same time step, capped at `OM@maxF`, so the allocations of all
fleets are solved jointly.

`Targeting` is the elasticity of effort intensity with respect to catch
rate:

- `0`: effort is spread evenly over space (in proportion to \\w_k\\),
  regardless of where the fish are.

- `1` (default): each area's share of effort is proportional to its
  exploitable biomass, discounted for the depletion caused by fishing
  within the time step; with light fishing this is its share of
  exploitable biomass. For `Mode = "Density"`, fishing mortality is then
  proportional to exploitable biomass density.

- Larger values concentrate effort in the areas with the highest catch
  rates; as `Targeting` increases the allocation approaches the ideal
  free distribution, where catch rates are equal across all fished
  areas.

The allocation does not depend on the number of areas: splitting an area
into identical parts leaves the effort and fishing mortality in it
unchanged. Areas with no exploitable biomass receive no effort when
`Targeting > 0`. Areas closed to the fleet for every stock
(`Closure = 0`) receive no effort, including under a user-specified
`Distribution`, whose share for a closed area goes to the fleet's open
areas.

### Effort-to-Trips Conversion and Angler Scaling

Bag-limit management procedures require the effort index to be expressed
as absolute angler trip counts. When `Units = "trips"` the effort array
is already on the trips scale and no conversion is needed.

When the bag limit is defined per angler (the default), `AnglerPerTrip`
provides the mean number of anglers per trip \\A_f(t)\\, such that the
fleet-level retention cap is:

\$\$C^{\text{bag}}\_f(t) = B_f \cdot A_f(t) \cdot T_f(t)\$\$

where \\B_f\\ is the bag limit in fish per angler per trip. The `Year`
dimension of `AnglerPerTrip` may be length 1 if the value is assumed
constant over time; it is replicated internally to match the full model
time series.

When the bag limit is defined per vessel (boat limit), `AnglerPerTrip`
is not used.

### Within-Trip Overdispersion: `Theta`

`Theta` (\\\theta\\) parameterises the negative binomial distribution
used by bag-limit management procedures to model within-trip catch
counts:

\$\$n\_{f}(t) \sim \text{NegBin}(\mu\_{f}(t),\\ \theta\_{f}(t))\$\$

where \\\mu\_{f}(t)\\ is the mean per-trip catch at time \\t\\ that
clears all other retention rules (size limits, discard mortality, etc.)

- i.e. what would be kept absent any bag limit. The bag limit itself
  then truncates \\n\_{f}(t)\\ at the cap; \\\mu\_{f}(t)\\ is the input
  to that truncation, not its output. The variance of within-trip catch
  (before truncation) is:

\$\$\text{Var}(n\_{f}) = \mu\_{f} +
\frac{\mu\_{f}^2}{\theta\_{f}(t)}\$\$

It determines the fraction of trips that catch at or above the bag limit
at any given mean catch rate, and therefore how strongly the regulation
constrains total retention as stock abundance changes.

Smaller values (e.g. 0.5-2) produce high trip-to-trip variability with
many zero-catch trips and occasional large catches, typical of
recreational marine fisheries. Larger values approach the Poisson
distribution. Only required when a bag-limit management procedure is
active for this fleet.

The `Year` dimension of `Theta` may be length 1 if the value is assumed
constant over time (the typical case, absent creel data suggesting
otherwise); it is replicated internally to match the full model time
series. A time-varying `Theta` can be supplied directly as a
`Sim x Year` array, e.g. to represent a hypothesis that within-trip
catch variability changes with stock depletion.

When trip-level creel data are available, `Theta` is estimated by
maximum likelihood fitting of the negative binomial to observed per-trip
counts. In the absence of creel data, `Theta` must be assumed

- e.g. a single plausible value, or a range sampled across simulations
  to test management performance against this uncertainty.

### Pass-Through Extraction

When `Effort` is a
[fleet](https://msetool.openmse.com/reference/fleet-class.md),
[effort](https://msetool.openmse.com/reference/effort-class.md),
[hist](https://msetool.openmse.com/reference/hist-class.md),
[obs](https://msetool.openmse.com/reference/obs-class.md),
[data](https://msetool.openmse.com/reference/data-class.md),
[advice](https://msetool.openmse.com/reference/advice-class.md),
[advicedata](https://msetool.openmse.com/reference/advicedata-class.md),
[imp](https://msetool.openmse.com/reference/imp-class.md), or
[mse](https://msetool.openmse.com/reference/mse-class.md) object (or a
list of [data](https://msetool.openmse.com/reference/data-class.md)
objects), `Effort()` returns the `Effort` slot of that object rather
than constructing a new one. For an
[om](https://msetool.openmse.com/reference/om-class.md) object, or a
list of [fleet](https://msetool.openmse.com/reference/fleet-class.md)
objects or a list of them by stock, it returns a list with the `Effort`
slot of each fleet, with the same structure as `OM@Fleet`.

`Effort(x) <- value` replaces the `Effort` slot of any of these objects
except [hist](https://msetool.openmse.com/reference/hist-class.md) and
[mse](https://msetool.openmse.com/reference/mse-class.md) objects. For
an [om](https://msetool.openmse.com/reference/om-class.md) object,
`value` is a single
[effort](https://msetool.openmse.com/reference/effort-class.md) object
when the OM has one stock and one fleet, a list named by fleet when it
has one stock and several fleets, and a list named by stock of lists
named by fleet when it has several stocks. For
[hist](https://msetool.openmse.com/reference/hist-class.md) and
[mse](https://msetool.openmse.com/reference/mse-class.md) objects, the
`df` argument controls whether a tidy `data.frame` (`TRUE`) or the raw
array (`FALSE`) is returned.

### Stock Targeting Resistance: `StockTargetingLambda`

When a fleet operates on several stock complexes, a single effort level
usually cannot meet every complex's TAC at once. Effort solving
therefore also adjusts each fleet's stock-targeting weights, subject to
a penalty on how far the mix moves from the previous year. The weight on
that penalty is derived per fleet from the historical variability of its
own targeting: a fleet whose mix has shifted a lot in the past is
allowed to shift it again cheaply, while a fleet with a stable record
resists.

The derived weight is normalised so that, at a multiplier of `1`,
shifting the targeting mix by a given proportion costs about as much as
missing the TAC by the same proportion.

`StockTargetingLambda` scales that derived weight, and is specified per
stock and fleet since it lives on the fleet object:

- `1` (or `NULL`) keeps the derived value: targeting shifts and TAC
  misses are weighted comparably.

- `0` removes the penalty, so the fleet reallocates targeting freely to
  hit its TACs.

- Values below `1` (say `0.1`) let targeting move more readily.

- Values above `1` hold the existing mix more strongly; by around `100`
  the mix is effectively fixed at the previous year's.

It has no effect on single-complex operating models, where there is no
competing TAC to reconcile against.

### Attaching to a Fleet

An [effort](https://msetool.openmse.com/reference/effort-class.md)
object can be attached to a
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) with
`Effort(Fleet) <- MyEffort` and retrieved with `Effort(Fleet)`.

## See also

- [effort](https://msetool.openmse.com/reference/effort-class.md) for
  the class definition and slot-level documentation.

- [`Fleet()`](https://msetool.openmse.com/reference/Fleet.md) for the
  enclosing fleet constructor.

- [`GenHistEffort()`](https://msetool.openmse.com/reference/GenHistEffort.md)
  for the data frame format used to generate stochastic historical
  effort.

- [`Catchability()`](https://msetool.openmse.com/reference/Catchability.md)
  for the gear efficiency that converts effort to fishing mortality.

- [`PopulateEffort()`](https://msetool.openmse.com/reference/PopulateEffort.md)
  for how effort, distribution, and targeting arrays are expanded across
  simulations and years.

openMSE Technical Manual: [Spatial Distribution of
Effort](https://docs.openmse.com/tech-historical.html#sec-tech-historical-effort),
[Spatial Effort
Allocation](https://docs.openmse.com/concept-spatial.html#sec-spatial-effort)

Other fleet:
[`Bioeconomic()`](https://msetool.openmse.com/reference/Bioeconomic.md),
[`Catchability()`](https://msetool.openmse.com/reference/Catchability.md),
[`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md),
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
## ---- Empty Effort object ----
# An empty Effort object is created by default when constructing a Fleet.
e <- Effort()
e
#> 
#> ── A  `?MSEtool::effort-class()` Object ──
#> 
#> `Effort`: not specified
#> `Units`: not specified
#> `Distribution`: not specified
#> `Targeting`: not specified
#> `ReleaseValue`: not specified
#> `Maximum`: not specified
#> `Mode`: "Density"
#> `TripsScalar`: not specified
#> `AnglerPerTrip`: not specified
#> `Theta`: not specified
#> `StockTargetingLambda`: not specified

## ---- Effort from a pre-specified array ----
# A Sim x Year numeric array can be supplied directly.
# Year dimnames must match the historical years of the OM.
hist_years <- 2000:2024
nSim <- 48

effort_array <- array(
  seq(0.2, 1, length.out = length(hist_years)),
  dim = c(1, length(hist_years)),
  dimnames = list(Sim = 1, Year = hist_years)
)

e_array <- Effort(Effort = effort_array, Units = "hours")
e_array_pop <- Populate(e_array, HistYears = hist_years, nSim = nSim, nArea = 3, seed = 42)
Effort(e_array_pop)
#>    Year
#> Sim 2000      2001      2002 2003      2004      2005 2006      2007      2008
#>   1  0.2 0.2333333 0.2666667  0.3 0.3333333 0.3666667  0.4 0.4333333 0.4666667
#>    Year
#> Sim 2009      2010      2011 2012      2013      2014 2015      2016      2017
#>   1  0.5 0.5333333 0.5666667  0.6 0.6333333 0.6666667  0.7 0.7333333 0.7666667
#>    Year
#> Sim 2018      2019      2020 2021      2022      2023 2024
#>   1  0.8 0.8333333 0.8666667  0.9 0.9333333 0.9666667    1

## ---- Effort from a data frame (stochastic) ----
# A data frame of control points can be supplied to generate a stochastic
# Sim x Year effort array via GenHistEffort(). Effort is sampled uniformly
# between Lower and Upper at each control year, linearly interpolated to
# annual resolution, perturbed by lognormal process error (CV), and
# normalised to 1 in the terminal year.
effort_df <- data.frame(
  Year  = c(2000, 2008, 2016, 2024),
  Lower = c(0,    0.3,  0.7,  1),
  Upper = c(0,    0.5,  0.9,  1),
  CV    = c(0.1,  0.1,  0.1,  0.1)
)

e_df <- Effort(Effort = effort_df, Units = "hours")
e_df_pop <- Populate(e_df, HistYears = hist_years, nSim = nSim, seed = 42)
Effort(e_df_pop) |> head()
#>    Year
#> Sim 2000       2001       2002      2003      2004      2005      2006
#>   1    0 0.05210375 0.12232321 0.1710039 0.2272233 0.2514333 0.3243297
#>   2    0 0.05365906 0.10887977 0.1898421 0.2484570 0.3390909 0.3301074
#>   3    0 0.07794055 0.14463511 0.2171915 0.2537507 0.3654734 0.4860790
#>   4    0 0.04554747 0.07697641 0.1117243 0.1554635 0.2445605 0.2801403
#>   5    0 0.04672446 0.07646065 0.1570350 0.2443767 0.2939402 0.2656331
#>   6    0 0.06030137 0.10192117 0.2053508 0.2223679 0.3566408 0.3863481
#>    Year
#> Sim      2007      2008      2009      2010      2011      2012      2013
#>   1 0.4232470 0.4721782 0.4657553 0.5348281 0.5428436 0.5791001 0.5822305
#>   2 0.4640680 0.4742172 0.5120278 0.5402842 0.6209965 0.6066623 0.6346924
#>   3 0.5098370 0.5531725 0.5137964 0.5672363 0.8192790 0.7556280 0.8670853
#>   4 0.3075275 0.3425292 0.3692890 0.4829944 0.5821893 0.6023996 0.6536845
#>   5 0.3426259 0.4096473 0.5239798 0.5050606 0.7004397 0.5818845 0.8156096
#>   6 0.5108810 0.5051965 0.5861961 0.5645514 0.6320831 0.7559592 0.6775243
#>    Year
#> Sim      2014      2015      2016      2017      2018      2019      2020
#>   1 0.8515797 0.7665776 0.8094363 0.7509237 0.7651567 1.0215804 0.8389963
#>   2 0.6983305 0.6563991 0.8370307 0.6725477 0.7866930 0.9150472 1.0224734
#>   3 0.7741147 0.8441082 1.1881814 1.2167050 0.9203468 1.1069110 1.0002713
#>   4 0.7634912 0.6840965 0.8482276 0.9426112 0.8349885 0.8071018 0.9459713
#>   5 0.7584940 0.8043698 0.8526973 0.8360513 0.8701278 0.9940562 0.9823881
#>   6 0.7700241 0.8170790 1.1281760 0.9632533 1.0888143 0.9190426 0.8895140
#>    Year
#> Sim      2021      2022      2023 2024
#>   1 0.9716364 0.9713066 0.8213812    1
#>   2 0.9673373 1.0036585 1.1476657    1
#>   3 1.1952535 1.0695175 1.0971332    1
#>   4 0.9004918 0.8218803 0.8618742    1
#>   5 1.1000940 1.0570056 0.9437785    1
#>   6 0.9885574 1.3116466 1.0752102    1

## ---- Spatial distribution across 3 areas ----
# Distribution must have dimensions Sim x Year x Area and sum to 1 over the
# Area dimension. Here effort is fixed: 50% in area 1, 30% in area 2, and
# 20% in area 3 across all simulations and years. Supplying non-NA values
# fixes those cells; the internal allocation algorithm only fills NA cells.
dist_array <- array(
  c(0.5, 0.3, 0.2),
  dim      = c(1, 1, 3),
  dimnames = list(Sim = 1, Year = hist_years[1], Area = 1:3)
)

e_dist <- Effort(Effort = effort_df, Distribution = dist_array, Units = "hours")
e_dist_pop <- Populate(e_dist, HistYears = hist_years, nSim = nSim, nArea = 3, seed = 42)
Distribution(e_dist_pop)
#> , , Area = 1
#> 
#>    Year
#> Sim 2000
#>   1  0.5
#> 
#> , , Area = 2
#> 
#>    Year
#> Sim 2000
#>   1  0.3
#> 
#> , , Area = 3
#> 
#>    Year
#> Sim 2000
#>   1  0.2
#> 

## ---- Targeting: how strongly effort follows the fish ----
# lambda = 0: effort spread evenly over space (equal F at equal density)
# lambda = 1: effort follows exploitable biomass (default)
# lambda = 3: effort concentrated where catch rates are highest
yr1 <- array(0, dim = c(1, 1), dimnames = list(Sim = 1, Year = hist_years[1]))

e_even  <- Effort(Effort = effort_df, Targeting = yr1)
e_high  <- Effort(Effort = effort_df, Targeting = yr1 + 3)

## ---- ReleaseValue: catch-and-release fleets ----
# 0 (default): only retained catch attracts effort
# 1: released catch attracts effort as much as retained catch
e_release <- Effort(Effort = effort_df, ReleaseValue = 1)

## ---- Mode: Density vs Biomass ----
# Mode = "Density" (default): F in an area is proportional to effort per unit
# area. Mode = "Biomass": each area is a discrete fishing ground and F is
# proportional to the effort share in that area.
e_density <- Effort(Effort = effort_df, Mode = "Density")
e_biomass <- Effort(Effort = effort_df, Mode = "Biomass")

## ---- Accessor and replacement functions ----
e <- Effort(Effort = effort_df, Units = "hours")

Mode(e)
#> [1] "Density"
Units(e)
#> [1] "hours"
Targeting(e)
#> NULL
ReleaseValue(e)
#> NULL
Distribution(e)
#> NULL
Maximum(e)
#> NULL

Mode(e) <- "Biomass"

## ---- Extracting Effort from a Fleet object ----
f <- Fleet(Name = "Trawl", Effort = e)
Effort(f)
#> 
#> ── A  `?MSEtool::effort-class()` Object ──
#> 
#> `Effort` data.frame
#> • Year: 2000, 2008, 2016, and 2024
#> • Lower: 0, 0.3, 0.7, and 1
#> • Upper: 0, 0.5, 0.9, and 1
#> • CV: 0.1, 0.1, 0.1, and 0.1
#> `Units`: "hours"
#> `Distribution`: not specified
#> `Targeting`: not specified
#> `ReleaseValue`: not specified
#> `Maximum`: not specified
#> `Mode`: "Biomass"
#> `TripsScalar`: not specified
#> `AnglerPerTrip`: not specified
#> `Theta`: not specified
#> `StockTargetingLambda`: not specified
```
