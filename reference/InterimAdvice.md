# Interim Advice for OM Objects

Access or replace the `InterimAdvice` slot of an
[om](https://msetool.openmse.com/reference/om-class.md) object:
analyst-supplied fixed or stochastic TAC/Effort values used for
"interim" projection years, i.e. years before `MPStartYear` in which the
MP is not called (see
[`MPStartYear()`](https://msetool.openmse.com/reference/MPStartYear.md)).
Also accepts [hist](https://msetool.openmse.com/reference/hist-class.md)
and [mse](https://msetool.openmse.com/reference/mse-class.md) objects,
extracting the embedded `OM` slot transparently.

## Usage

``` r
InterimAdvice(x)

InterimAdvice(x) <- value
```

## Arguments

- x:

  An [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- value:

  Replacement value; a `data.frame` as described in *Format* below, or
  `NULL`.

## Value

- `InterimAdvice()` returns the value of the `InterimAdvice` slot.

- `InterimAdvice<-()` returns `x` with the `InterimAdvice` slot updated.

## Details

When the historical period ends before MPs should actually start being
applied (e.g. the OM is conditioned on data to 2024 but MPs will not be
implemented until 2028), set `MPStartYear` to the first calendar year
MPs should run. Projection years before `MPStartYear` are "interim"
years: the MP is not called, `Imp` (implementation error) is bypassed
since these values represent actual/plausible realised catch or effort
rather than a management recommendation, and advice is instead taken
from `InterimAdvice`.

### Format

`InterimAdvice` is a `data.frame` with columns:

- `Year`: an interim timestep, i.e. a value of `Years(OM, "Projection")`
  before `MPStartYear`. See *Annual and seasonal values* below.

- `Complex`: stock complex name, matching `names(OM@Complexes)`.
  Optional when the OM has a single complex, in which case every row
  applies to it; required when there is more than one.

- `Fleet`: optional; fleet name, or `NA` for a complex total. A
  `Fleet = NA` row gives the total for the fleets not listed
  individually in the same Year x Complex x Type, split among them by
  [`FleetAllocation()`](https://msetool.openmse.com/reference/FleetAllocation.md)
  (TAC) or
  [`EffortAllocation()`](https://msetool.openmse.com/reference/EffortAllocation.md)
  (absolute Effort). A relative Effort total applies to each of those
  fleets.

- `Type`: `"TAC"` or `"Effort"`.

- `Mean`: point estimate, natural scale. Must be `>= 0` (e.g. `0` for a
  fleet with no historical catch, maintained as a closure in interim
  years).

- `CV`: optional; coefficient of variation of a lognormal multiplier
  with mean 1. `NA`/`0` (default) gives a fixed, deterministic value.
  May differ among rows, e.g. `0` for fleets with reported catch and
  `> 0` for fleets with assumed catch. One standard-normal deviate is
  drawn per simulation for each calendar year x Complex x Type x Fleet
  and shared by that fleet's seasonal rows; each row converts it to a
  multiplier with its own `CV`. Draws are independent among fleets. A
  `Fleet = NA` total is one draw, split among its fleets as described
  above.

- `Max`: optional; upper bound on the drawn value. A fleet's deviate is
  truncated so that none of its rows in the calendar year exceeds its
  `Max`. `Mean` is the mean before truncation; the realised mean is
  lower. `NA` (default) gives no bound. If supplied, must be `>= Mean`.

- `TACType`: `"Removals"` (default) or `"Landings"`; only used for
  `"TAC"` rows.

- `TACUnit`: units of `Mean` and `Max` for `"TAC"` rows, as in
  [`Advice()`](https://msetool.openmse.com/reference/Advice.md):
  `"Biomass"` (default), `"Number"`, or a catch unit such as
  `Data@Landings@Units` (e.g. `"t"`, `"kg"`, `"n"`), which is stored as
  `"Biomass"` or `"Number"`. The TAC is not rescaled, so a TAC in
  biomass is in the OM's `Weight` units. May differ among fleets.

- `EffType`: `"Abs"` (default) or `"Rel"`; only used for `"Effort"`
  rows. `"Abs"` is absolute effort. `"Rel"` is a multiplier on the
  fleet's effort in the last complete historical year, applied season by
  season, so `1` repeats that year's effort and seasonal pattern.

### Annual and seasonal values

For each calendar year x Complex x Type x Fleet (with `Fleet = NA`
treated as its own entry), supply either:

- one row with the integer calendar year: an annual value. For seasonal
  OMs (`Seasons > 1`), an annual TAC is split across seasons by
  [`SeasonalAllocation()`](https://msetool.openmse.com/reference/SeasonalAllocation.md).
  An annual absolute Effort is the fleet's total effort for the year,
  split across seasons in proportion to the fleet's historical effort in
  each season over the last `OM@Control$SeasonalAllocationYears`
  historical years (default 5). An annual relative Effort multiplies the
  effort in each season of the last complete historical year; or

- one row for every timestep of that year (the integer year is the first
  season): a value for each season, used as given.

Interim Effort sets each fleet's total effort only. Its split across
areas is calculated by the operating model in each timestep, as for
effort advice from an MP, except for fleets with a user-specified
historical `Distribution` in
[`Effort()`](https://msetool.openmse.com/reference/Effort.md), which
keep their area split from the same season of the last historical year.

Different fleets in the same year may use different forms. Every complex
must have rows in every interim year, and within each calendar year x
Complex x Type every fleet must be covered, either by its own rows or by
a `Fleet = NA` row. `InterimAdvice` must be supplied if and only if
`MPStartYear` leaves at least one interim year. These rules are checked
at the start of
[`Project()`](https://msetool.openmse.com/reference/Project.md), and any
violation is an error.

## See also

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  constructor, [om](https://msetool.openmse.com/reference/om-class.md)
  for the class definition.

- [`MPStartYear()`](https://msetool.openmse.com/reference/MPStartYear.md)
  for the slot controlling when interim years end.

- [`OM()`](https://msetool.openmse.com/reference/OM.md) for the
  accessors of the other `OM` slots.

openMSE Technical Manual: [Implementing Management
Advice](https://docs.openmse.com/concept-advice-implementation.html),
[Management Intervals and Interim
Years](https://docs.openmse.com/tech-advice-implementation.html#sec-tech-advice-intervals)

Other om:
[`CatchFrac()`](https://msetool.openmse.com/reference/FleetAllocation.md),
[`ComplexOM`](https://msetool.openmse.com/reference/ComplexOM.md),
[`Complexes()`](https://msetool.openmse.com/reference/Complexes.md),
[`DataLag()`](https://msetool.openmse.com/reference/DataLag.md),
[`EffortAllocation()`](https://msetool.openmse.com/reference/EffortAllocation.md),
[`Herm()`](https://msetool.openmse.com/reference/Herm.md),
[`HermOM`](https://msetool.openmse.com/reference/HermOM.md),
[`HistoricalWeight()`](https://msetool.openmse.com/reference/SeasonalAllocation.md),
[`Interval()`](https://msetool.openmse.com/reference/Interval.md),
[`MPStartYear()`](https://msetool.openmse.com/reference/MPStartYear.md),
[`MultiStockOM`](https://msetool.openmse.com/reference/MultiStockOM.md),
[`OM()`](https://msetool.openmse.com/reference/OM.md),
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
om <- OM(CurrentYear = 2023, MPStartYear = 2028)
InterimAdvice(om) <- data.frame(
  Year = 2024:2027, Type = "TAC", Mean = 1000, CV = 0.2, Max = 1200
)
InterimAdvice(om)
#>   Year Type Mean  CV  Max
#> 1 2024  TAC 1000 0.2 1200
#> 2 2025  TAC 1000 0.2 1200
#> 3 2026  TAC 1000 0.2 1200
#> 4 2027  TAC 1000 0.2 1200
```
