# Management Advice Constructor and Accessors

Construct an
[advice](https://msetool.openmse.com/reference/advice-class.md) object
defining management advice returned by a management procedure.

## Usage

``` r
Advice(
  TAC = NULL,
  TACType = "Removals",
  TACUnit = "Biomass",
  Effort = NULL,
  EffType = "Rel",
  Closure = NULL,
  Selectivity = NULL,
  Retention = NULL,
  DiscardMortality = NULL,
  BagLimit = NULL,
  LimitType = "angler",
  ClosureMode = "discard",
  Misc = list()
)

TAC(x) <- value

TACType(x)

TACType(x) <- value

TACUnit(x)

TACUnit(x) <- value

EffType(x)

EffType(x) <- value

BagLimit(x)

BagLimit(x) <- value

LimitType(x)

LimitType(x) <- value

ClosureMode(x)

ClosureMode(x) <- value

Advice(x) <- value
```

## Arguments

- TAC:

  Numeric vector specifying total allowable catch. See `Details`

- TACType:

  Character. Does the TAC refer to `"Removals"` (default) or
  `"Landings"`. Either length 1 (applied to all fleets) or a character
  vector of length `nFleet`.

- TACUnit:

  Character. Units in which the TAC is expressed: `"Biomass"` (default),
  `"Number"`, or a catch unit such as `Data@Landings@Units` (e.g. `"t"`,
  `"kg"`, `"n"`), which is stored as `"Biomass"` or `"Number"`. The TAC
  is not rescaled, so a TAC in biomass is in the OM's `Weight` units.
  Either length 1 (applied to all fleets) or a character vector of
  length `nFleet`.

- Effort:

  Numeric vector or matrix specifying relative or absolute fishing
  effort. See `Details`

- EffType:

  Character. Effort interpretation: `"Rel"` for relative to the last
  historical year, or `"Abs"` for absolute effort units (in units of
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md)). Either
  length 1 (applied to all fleets) or a character vector of length
  `nFleet`. Default is `"Rel"`.

- Closure:

  Numeric vector or array specifying spatial closures. See `Details`

- Selectivity:

  A
  [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md)
  object or an `nFleet`-length list of such objects. See `Details`

- Retention:

  A [`Retention()`](https://msetool.openmse.com/reference/Retention.md)
  object or an `nFleet`-length list of such objects. See `Details`

- DiscardMortality:

  A
  [`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)
  object or an `nFleet`-length list of such objects. See `Details`

- BagLimit:

  Numeric vector or `NULL`. Bag limit in fish per angler per trip (when
  `LimitType = "angler"`) or fish per vessel per trip (when
  `LimitType = "boat"`), for this stock's catch by each fleet. Accepted
  forms:

  - `NULL` (default): no bag limit regulation is active for any fleet.

  - Single numeric value: the same limit applied to all fleets.

  - Numeric vector of length `nFleet`: fleet-specific bag limits. `NA`
    for a given fleet position means no limit applies to that fleet.

  The bag limit stays in place until the MP returns another `BagLimit`;
  `NA` removes the limit for that fleet. See Details.

  An aggregate bag limit pooling catch across several stocks for one
  fleet is declared separately via
  [`AggregateBagLimit()`](https://msetool.openmse.com/reference/AggregateBagLimit.md),
  available to `mmp`-class management procedures. A stock's own
  `BagLimit` then acts as an optional species-specific sub-cap within
  that pooled limit for any stock included in the group.

- LimitType:

  Character or `NULL`. Whether `BagLimit` is a per-angler or per-vessel
  regulation. Either length 1 (applied to all fleets) or a character
  vector of length `nFleet`. Valid values:

  - `"angler"` (default): limits are per angler per trip; the
    fleet-level retention cap is \\B_f \cdot A\_{f,t} \cdot T\_{f,t}\\,
    where \\A\_{f,t}\\ is mean anglers per trip
    ([`AnglerPerTrip()`](https://msetool.openmse.com/reference/Effort.md))
    and \\T\_{f,t}\\ is the number of trips
    ([`TripsScalar()`](https://msetool.openmse.com/reference/Effort.md)).

  - `"boat"`: limits are per vessel per trip; the fleet-level retention
    cap is \\B_f \cdot T\_{f,t)}\\, and
    [`AnglerPerTrip()`](https://msetool.openmse.com/reference/Effort.md)
    is not used.

- ClosureMode:

  Character or `NULL`. Determines what happens to fish caught beyond the
  bag limit. Either length 1 (applied to all fleets) or a character
  vector of length `nFleet`. Valid values:

  - `"discard"` (default): anglers keep fishing and release fish beyond
    the bag; discard mortality is applied via the fleet's
    [`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)
    object.

  - `"stop"`: anglers stop fishing once the bag is reached, so fish
    beyond the bag, and any undersized fish that would have been caught
    in the remaining fishing time, are never caught.

- Misc:

  Miscellaneous list. Will be passed to `Data@Misc` in following time
  steps.

- x:

  An [advice](https://msetool.openmse.com/reference/advice-class.md)
  object, for the accessor and replacement functions below; a
  [data](https://msetool.openmse.com/reference/data-class.md) object,
  for `Advice<-`.

- value:

  The replacement value, for the replacement functions below.

## Value

- `Advice()` returns an
  [advice](https://msetool.openmse.com/reference/advice-class.md)
  object; an
  [advicedata](https://msetool.openmse.com/reference/advicedata-class.md)
  object (or a list of them) when `TAC` is a
  [data](https://msetool.openmse.com/reference/data-class.md) object or
  list; and a data frame when `TAC` is an
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- [`TAC()`](https://msetool.openmse.com/reference/TAC.md), `TACType()`,
  `TACUnit()`,
  [`Effort()`](https://msetool.openmse.com/reference/Effort.md),
  `EffType()`,
  [`Closure()`](https://msetool.openmse.com/reference/Fleet.md),
  [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md),
  [`Retention()`](https://msetool.openmse.com/reference/Retention.md),
  [`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md),
  `BagLimit()`, `LimitType()`, `ClosureMode()`,
  [`Misc()`](https://msetool.openmse.com/reference/Metadata.md) return
  the corresponding slot from an
  [advice](https://msetool.openmse.com/reference/advice-class.md) object
  `x`.

- Their replacement forms (e.g. `TAC<-`) return `x` with the
  corresponding slot updated.

- `Advice<-` returns the
  [data](https://msetool.openmse.com/reference/data-class.md) object `x`
  with its `Advice` slot replaced by the
  [advicedata](https://msetool.openmse.com/reference/advicedata-class.md)
  object `value`.

## Details

`Advice()` constructs a container for management regulations returned by
a management procedure. All slots are optional; any regulation not
supplied will remain unchanged from the previous time step.

The management regulations in an `Advice` object will be applied in the
year/time-step that the `Advice` object is produced (i.e., when the MP
is run) and will apply to all future time-steps until a new `Advice`
object is returned by an MP.

The `Closure`, `Selectivity`, `Retention`, and `DiscardMortality`
regulations (if any) are applied first before calculating the fishing
mortality corresponding with `TAC`.

If both `TAC` and `Effort` regulations are returned, the expected
fishing effort will be calculated to achieve a catch equal to the `TAC`.
If the expected effort is greater than that set in `Effort`, the catch
will be constrained to that corresponding with `Effort`. Otherwise, the
actual fishing effort will be lower than `Effort`.

### Valid Configurations for Management Regulations

There are several options for populating the slots in an `Advice`
object:

### TAC

Total allowable catch in units of `"Biomass"` (default) or `"Number"`
(see `TACUnit`). `TACType` and `TACUnit` are each either length 1
(applied uniformly across all fleets) or a character vector of length
`nFleet` specifying per-fleet values.

- single numeric value: global TAC distributed across the stocks and
  fleets in the
  [`Data()`](https://msetool.openmse.com/reference/Data.md) object
  according to `FleetAllocation(OM)`.

- numeric vector length `nFleet`: fleet-specific TAC. A vector named by
  fleet (see
  [`FleetNames()`](https://msetool.openmse.com/reference/Names.md)) is
  matched to the fleets by name, e.g.
  `TAC = c(Longline = 1000, Purse = 500)`. If any element is unnamed,
  the values are taken in fleet order.

A fleet with zero catchability for every stock in the complex (see
[`CatchFrac()`](https://msetool.openmse.com/reference/FleetAllocation.md))
is not controlled by that complex's TAC.

### Effort

Either in absolute units corresponding with fleet-specific effort
(`EffType = "Abs"`), or relative to the effort in the last historical
year (`EffType = "Rel"`; default). `EffType` is either length 1 (applied
uniformly across all fleets) or a character vector of length `nFleet`
specifying per-fleet values.

Note that when `Effort` is supplied as a matrix (fleet x area), it is
always treated as absolute regardless of `EffType`.

- single numeric value:

  - If `EffType`=`"Rel"`: Effort relative to last historical year,
    applied to all fleets. E.g., if `Effort=0.5`, effort for all fleets
    will be set to half the effort in the last historical year.

  - If `EffType`=`"Abs"`: the total effort, split across fleets
    according to
    [`EffortAllocation()`](https://msetool.openmse.com/reference/EffortAllocation.md)
    (unless provided as a length `nFleet` vector, which is already
    fleet-specific). Note that in this case all fleets in the OM must
    have the same units for `Effort`).

- numeric vector length `nFleet`: Fleet-specific relative or absolute
  Effort. A vector named by fleet is matched to the fleets by name. If
  any element is unnamed, the values are taken in fleet order.

- numeric matrix: Fleet- and Area-specific absolute Effort. Must have
  `nFleet` rows and `nArea` columns. Rows named by fleet are matched to
  the fleets by name.

Effort given as a single value or a fleet vector is distributed across
areas by the operating model in every time step.

### TAC and Effort in later time steps

A `TAC` or `Effort` advised for a fleet stays in place until the MP
replaces it:

- An `Advice` object with neither `TAC` nor `Effort` repeats the
  previous `TAC` (with its `TACType`, `TACUnit` and any `Effort` cap)
  and the previous `Effort`.

- A fleet with no `TAC` (`NULL` or `NA`) and no `Effort` keeps the last
  `Effort` advised for it, including its split across areas when
  `Effort` was a fleet x area matrix. If no `Effort` has been advised
  for the fleet, or a `TAC` replaced it, the fleet fishes the effort of
  the same season in the last historical year.

- A `TAC` for a fleet replaces that fleet's earlier `Effort` (an
  `Effort` returned with the `TAC` is a cap on the effort used to catch
  it). An `Effort` without a `TAC` replaces the earlier `TAC`.

Implementation error is applied to a repeated `TAC` or `Effort` in each
year. A `TAC` from interim advice is not repeated.

### Closure

Can only be `0` (closed) or `1` (open). Otherwise will be converted to
`0` (`Closure`\<0.5) or `1`

- vector length `nArea`

- matrix with `nFleet` rows and `nArea` columns: fleet-specific
  closures.

The closure applies to the stocks in the complex that returned it. A
fleet does not fish an area that is closed to it for every stock it
catches; any effort it would have put there, including a fleet- and
area-specific `Effort`, goes to its open areas. In an area closed for
some of its stocks only, the fleet keeps fishing and releases the closed
stocks, with discard mortality from the fleet's
[`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)
object.

### Selectivity

Either a
[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md)
object, or a list length `nFleet` of `Selectivity` objects, one per
fleet.

If a single `Selectivity` object, the prescribed selectivity schedule is
applied to all fleets.

A list is matched to the fleets by name if it is named with the fleet
names, and by position otherwise. A `NULL` element leaves that fleet's
current schedule unchanged, e.g.
`list(Longline = Selectivity(Pars = list(L5 = 40, LFS = 60)), Trawl = NULL)`.

A `MeanAtLength` (or `MeanAtWeight`) schedule is applied on the size
classes the fleet already uses (the stock's classes unless the fleet
defines its own). If `Classes` is omitted, the schedule must have one
value per fleet class. If `Classes` differ from the fleet's classes,
each fleet class takes the value of the supplied bin containing its
midpoint.

For a stock complex, the schedule applies to every stock in the complex.
A `MeanAtAge` schedule (other than a single value for all ages) requires
the stocks to share the same age classes, and a `MeanAtLength` or
`MeanAtWeight` schedule without `Classes` requires them to share the
same size classes. Otherwise use `Pars`, or give `Classes` with the
at-size schedule.

See section below for more details.

### Retention

Same as described for `Selectivity`, but for
[`Retention()`](https://msetool.openmse.com/reference/Retention.md)
objects.

### Discard Mortality

Same as described for `Selectivity`, but for
[`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)
objects.

### Bag Limit

`BagLimit`, `LimitType`, and `ClosureMode` together define a bag-limit
regulation for this stock's catch by each fleet: the number of fish an
angler (or vessel) may retain per trip. `NA` in a fleet position of
`BagLimit` means no limit applies for that fleet.

The number of fish per trip that would be kept without the bag limit
(those that pass all other retention rules) is negative binomial, \\X
\sim NB(\mu, \theta)\\, with mean \\\mu\\ and overdispersion \\\theta\\
from the fleet's
[`Theta()`](https://msetool.openmse.com/reference/Effort.md). Fish
caught but not kept for other reasons (e.g. undersized) do not count
toward the bag. Each trip keeps \\\min(X, B)\\ fish for a bag \\B\\ (per
vessel, or anglers per trip times the per-angler limit), so the fraction
of the catch kept is

\$\$\rho = \frac{E\[\min(X, B)\]}{\mu}\$\$

The bag limit binds whenever some trips would exceed it, even when the
mean catch per trip is below the bag.

- `ClosureMode = "discard"`: retention is multiplied by \\\rho\\. The
  released fish are subject to the fleet's
  [`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md).

- `ClosureMode = "stop"`: fishing time per trip is multiplied by
  \\\rho\\ with the number of trips unchanged, so fishing mortality on
  all fish the fleet encounters falls by \\\rho\\. Where several
  stop-mode limits apply to one fleet, the most restrictive sets its
  fishing time. The fleet's effort in the projection is the shortened
  fishing effort; observed effort data are based on trips.

[`BagLimitEffect()`](https://msetool.openmse.com/reference/BagLimitEffect.md)
reports the trips, fishing-time fraction and retention fraction for each
simulation, time step, fleet and stock.

\\\mu\\ is the catch per trip at full retention and fishing time given
the population under the bag limit, so \\\rho\\ accounts for the lower
fishing mortality the limit itself causes. The number of trips is the
fleet's effort converted with
[`TripsScalar()`](https://msetool.openmse.com/reference/Effort.md) (or
the effort itself when its units are trips). Bag limits are in numbers
of fish.

When the MP also sets a `TAC`, the fleet's effort is solved so that the
TAC is caught given the bag limit. A bag limit lowers the catch per
trip, so catching the TAC takes more trips; with `"discard"` the
released fish add to the removals, and a `TACType = "Removals"` TAC
includes them. With `"stop"`, the fleet's maximum effort
([`Maximum()`](https://msetool.openmse.com/reference/Effort.md), or
advised `Effort`) is reached sooner: where the TAC cannot be caught
within it, the fleet fishes at that maximum (see
[`TACAttainment()`](https://msetool.openmse.com/reference/TACAttainment.md)).

A bag limit pooling catch across several stocks for one fleet (rather
than a single stock's own catch) is declared separately via
[`AggregateBagLimit()`](https://msetool.openmse.com/reference/AggregateBagLimit.md),
available to `mmp`-class management procedures. A stock's own `BagLimit`
may still be set for any stock included in such a group, acting as a
species-specific sub-cap within the pooled limit: fish of that stock
beyond its sub-cap are always released, and only the kept fish count
toward the pooled limit.

### Misc

A list of miscellaneous information that needs to be stored and accessed
by the MP in future timesteps. Contents of `Advice@Misc` will be
available in the `Data@Misc` slot in subsequent time steps.

`Advice@Misc` replaces `Data@Misc` as a whole, so an MP that keeps state
across management cycles should start from `Data@Misc` and add to it.
When an MP is called in a projection, the framework also sets
`Data@Misc$MPName`, `Data@Misc$StockName`, `Data@Misc$AdviceYear` (the
time step the advice is first applied in), and `Data@Misc$Interval` (the
management interval in years); these are reset at every call.

### Populating Selectivity, Retention, and Discard Mortality Objects

The `Selectivity`, `Retention`, and `DiscardMortality` objects are used
to set the selectivity-, retention-, and discard mortality- at-age or
-at-size schedules.

If values are provided for these slots in the `Advice` object, the new
regulations/specifications will apply to all future time steps until
modified again by the `MP`.

Values can be set for these objects in the following ways:

- `MeanAtAge`:

  - A numeric vector length `nAge`, where `nAge` is the number of age
    classes for the stock (or stocks) that are being managed by the
    `MP`.

  - For area-specific schedules, a numeric matrix with `nAge` rows and
    `nArea` columns.

- `MeanAtLength`:

  - A numeric vector length `nClass`, where `nClass` is the number of
    length classes for the stock (or stocks) that are being managed by
    the `MP`. The `Classes` slot can be used to set the size classes
    corresponding with `MeanAtLength`. Otherwise, the classes will be
    taken from the corresponding `Length` object in the `OM`(if they
    exist, otherwise an error).

  - For area-specific schedules, a numeric matrix with `nClass` rows and
    `nArea` columns.

- `MeanAtWeight`:

  - A numeric vector length `nClass`, where `nClass` is the number of
    weight classes for the stock (or stocks) that are being managed by
    the `MP`. The `Classes` slot can be used to set the size classes
    corresponding with `MeanAtWeight`. Otherwise, the classes will be
    taken from the corresponding `Weight` object in the `OM` (if they
    exist, otherwise an error).

  - For area-specific schedules, a numeric matrix with `nClass` rows and
    `nArea` columns.

- `Pars` and `Model`: for `Selectivity` and `Retention` only.

These slots can be used to set the age- or size-schedules using
parameters and a model. See
[`SelectivityModels()`](https://msetool.openmse.com/reference/Selectivity-Models.md)
and
[`RetentionModels()`](https://msetool.openmse.com/reference/Retention-Models.md)
for a details of built-in models.

`Pars` should be a named list of parameters, where each parameter can be
either a single numeric value, or a numeric vector length `nArea` for
area-specific schedules.

### Pass-Through Extraction

When `TAC` is a
[data](https://msetool.openmse.com/reference/data-class.md) object (or a
list of them), `Advice()` returns its `Advice` slot, an
[advicedata](https://msetool.openmse.com/reference/advicedata-class.md)
object.

When `TAC` is an
[mse](https://msetool.openmse.com/reference/mse-class.md) object,
`Advice()` returns a data frame of the advice applied in each projection
time step for each MP, simulation, and fleet, with one row per value. In
time steps between management updates, the advice is the advice last
returned by the MP. Columns:

|  |  |
|----|----|
| Column | Description |
| `Sim` | Simulation |
| `Stock` | Stock complex for `TAC`, `Effort`, `Closure`, and `BagLimit`; stock for the size regulations |
| `MP` | Management procedure |
| `Year` | Time step |
| `Period` | `"Projection"` |
| `Fleet` | Fleet |
| `Area` | Area, for area-specific advice and the size regulations; otherwise `NA` |
| `Variable` | `"TAC"`, `"Effort"`, `"Closure"`, `"BagLimit"`, `"Selectivity"`, `"Retention"`, or `"DiscardMortality"` |
| `Type` | `TACType` for `TAC`; `EffType` for `Effort`; `LimitType` and `ClosureMode` for `BagLimit`; `"Age"` or `"Length"` for the size regulations |
| `Units` | `TACUnit` for `TAC`; `"Number"` for `BagLimit` |
| `Class` | Age or length class, for the size regulations |
| `Value` | Value of the advice |

- `TAC` and `Effort` are the values the MP returned. `NA` effort means
  the MP returned no TAC or effort, so each fleet kept its previous
  effort.

- A `Closure` applies until the MP returns a new one, so it is filled
  forward from the time step it was returned.

- `BagLimit` applies only in time steps where the advice includes it.

- `Selectivity`, `Retention`, and `DiscardMortality` are the at-age and
  at-length schedules applied in each projection time step, for MPs that
  changed them from the operating model.

[`TACs()`](https://msetool.openmse.com/reference/TACs.md) returns the
TAC advice alone.

## See also

- [advice](https://msetool.openmse.com/reference/advice-class.md) for
  the class definition and slot-level documentation.

- [`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md),
  [`Retention()`](https://msetool.openmse.com/reference/Retention.md),
  [`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)
  for gear regulation sub-objects.

- [`TripsScalar()`](https://msetool.openmse.com/reference/Effort.md),
  [`AnglerPerTrip()`](https://msetool.openmse.com/reference/Effort.md)
  for the effort-to-trips and angler-scaling parameters consumed by the
  bag limit model.

- [`Theta()`](https://msetool.openmse.com/reference/Effort.md) for the
  within-trip catch overdispersion parameter.

openMSE Technical Manual: [The Advice
Object](https://docs.openmse.com/mp-advice-object.html), [Management
Procedures](https://docs.openmse.com/mp-management-procedures.html)

## Examples

``` r

Advice(TAC = 1000)
#> 
#> ── A  `?MSEtool::advice-class()` Object ──
#> 
#> `TAC`: 1000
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
```
