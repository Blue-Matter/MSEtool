# Combine Multiple Fleets into a Single Fleet

Combines several fleets into a new aggregated fleet within an Operating
Model, preserving the overall fishery dynamics that would result from
the disaggregated fleets.

## Usage

``` r
CombineFleets(OM, FleetList = NULL, silent = FALSE)
```

## Arguments

- OM:

  An [`OM()`](https://msetool.openmse.com/reference/OM.md) object.

- FleetList:

  A named list of character vectors. Each element names the fleets to
  merge, and the element's name becomes the name of the new combined
  fleet. Multiple entries combine multiple sets of fleets
  simultaneously. Defaults to `NULL`, which combines every fleet in `OM`
  into one, named `"Combined"`.

- silent:

  `logical(1)`. If `TRUE`, suppresses informational console messages.
  Defaults to `FALSE`.

## Value

An updated [`OM()`](https://msetool.openmse.com/reference/OM.md) object
in which each set of fleets named in `FleetList` has been replaced by a
single aggregated fleet across all stocks.

For each entry in `FleetList`, the first named fleet is replaced
in-place by the combined fleet and the remaining fleets are dropped.
Combination preserves aggregate fishing mortality, selectivity,
retention, discard mortality, and weight-at-age.

### Combination equations

Let \\F^{apical}\_f\\ be the apical fishing mortality for fleet \\f\\,
and \\s_f(a)\\, \\r_f(a)\\, \\d_f(a)\\ be selectivity, retention, and
discard mortality at age \\a\\.

**F-at-age (interaction)** \$\$F\_{combined}(a) = \sum_f F^{apical}\_f
\cdot s_f(a)\$\$

**Apical F and effort** \$\$F^{apical}\_{combined} = \max_a
F\_{combined}(a)\$\$ the peak of the summed age curve. \\q\\ for the
combined fleet is taken from the first fleet, and effort is recovered as
\\F^{apical}\_{combined} / q\\.

Because effort has no stock dimension (one effort series drives every
stock a fleet interacts with) this reconstruction can only define effort
for the first stock processed. For every other stock, effort is reused
from that first stock's reconstruction, and the difference is instead
absorbed into that stock's own \\q\\, so \\q\_{combined,stock} =
F^{apical}\_{combined,stock} / \text{Effort}\_{ref}\\ still reproduces
that stock's true apical F exactly.

**Selectivity** \$\$s\_{combined}(a) = F\_{combined}(a) \\/\\ \max_a
F\_{combined}(a)\$\$

**Retention** \$\$r\_{combined}(a) = \frac{\sum_f F^{apical}\_f \cdot
s_f(a) \cdot r_f(a)}{F\_{combined}(a)}\$\$

**Discard mortality** (age-specific F-weighted average on the
instantaneous-rate scale) \$\$m\_{combined}(a) = 1 - \exp\\\left(
-\frac{\sum_f
F\_{combined,f}(a)\cdot(-\log(1-d_f(a)))}{F\_{combined}(a)} \right)\$\$

**WeightFleetSelected** (age-specific interaction-F-weighted average)
\$\$W^{sel}\_{combined}(a) = \frac{\sum_f F\_{combined,f}(a)\cdot
W^{sel}\_f(a)}{F\_{combined}(a)}\$\$

**WeightFleetRetained** (age-specific retained-F-weighted average)
\$\$W^{ret}\_{combined}(a) = \frac{\sum_f
F^{retain}\_{combined,f}(a)\cdot
W^{ret}\_f(a)}{F^{retain}\_{combined}(a)}\$\$

**Years with zero F**

In a year and simulation where every combined fleet has zero F, the
selectivity, retention, discard mortality, and weight-at-age curves
above use each fleet's catchability \\q_f\\ in place of
\\F^{apical}\_f\\, or equal weights if every \\q_f\\ is also zero.

### Fleet settings

Weights \\w_f\\ are each fleet's share of the summed apical F in each
simulation and historical year (equal shares where the total is zero).

- `Effort@Targeting` and `Effort@StockTargetingLambda` are the
  \\w_f\\-weighted means of the fleets' values.

- `Effort@Distribution` is the \\w_f\\-weighted mean of the fleets'
  fixed distributions, and is derived dynamically unless every fleet has
  one.

- `Effort@Units` are the first fleet's units, since effort is recovered
  from its catchability.

- `Closure`: an area is open to the combined fleet where any of its
  fleets is open.

- Projected catchability (from `qInc`/`qCV`) is \\q\_{combined}(y) =
  q\_{combined}(y_c) \sum_f w_f(y_c)\\ q_f(y) / q_f(y_c)\\, where
  \\y_c\\ is the last historical year.

- Fleets must share `Effort@Mode`, and bag-limit settings
  (`TripsScalar`, `AnglerPerTrip`, `Theta`) cannot be combined; either
  is an error.

The combined fleet uses the first fleet's
[`Obs()`](https://msetool.openmse.com/reference/Obs.md) and
[`Imp()`](https://msetool.openmse.com/reference/Imp.md) objects.

### Data

For each stock's
[`Data()`](https://msetool.openmse.com/reference/Data.md) object:

- `Landings`, `Discards`, and `Effort` values are summed across the
  combined fleets in each year, and are `NA` in years with no data for
  any of them. `CV` is \\\sqrt{\sum_f (CV_f \cdot x_f)^2} / \sum_f
  x_f\\, and `Ref`/`RefCV` are combined in the same way. Catch units
  must match; effort recorded in different units is dropped for the
  combined fleet.

- `CPUE` and `Survey` indices named after combined fleets stay in their
  slot, and each gets its own
  [`Obs()`](https://msetool.openmse.com/reference/Obs.md) entry that
  carries the fleet's index observation settings and, unless the index
  has its own selectivity, the fleet's selectivity-at-age from before
  combining. An index keeps its fleet's name, with a `" CPUE"` or
  `" Survey"` suffix where that name is taken by a fleet or another
  index.

- `LandingsAtAge`/`DiscardsAtAge` counts are summed across the combined
  fleets. `LandingsAtSize`/`DiscardsAtSize` counts are summed when every
  fleet shares the same size-class bins (within floating-point
  tolerance), and dropped otherwise. Counts are `NA` in years with no
  sample for any of the fleets.

Catch, effort, and composition data held by only some fleets of a group
are dropped for the combined fleet, since the combined total is unknown.
Each drop is recorded as an assumption in the stock's `Data` object (see
[`Log()`](https://msetool.openmse.com/reference/Log.md)).

### Allocations

[`FleetAllocation()`](https://msetool.openmse.com/reference/FleetAllocation.md)
and
[`CatchFrac()`](https://msetool.openmse.com/reference/FleetAllocation.md)
shares are summed across the combined fleets. For each complex with a
[`SeasonalAllocation()`](https://msetool.openmse.com/reference/SeasonalAllocation.md),
the combined fleet's seasonal shares are the `FleetAllocation`-weighted
mean of its fleets' shares.
[`HistoricalWeight()`](https://msetool.openmse.com/reference/SeasonalAllocation.md)
is combined the same way for complexes where `SeasonalAllocation` is
derived. If `FleetAllocation` is not set, the fleets' values must be
identical.
[`EffortAllocation()`](https://msetool.openmse.com/reference/EffortAllocation.md)
is reset, and derived again in
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md).

### Interim advice

[`InterimAdvice()`](https://msetool.openmse.com/reference/InterimAdvice.md)
rows for the combined fleets are replaced by one row per timestep for
the new fleet. `Fleet = NA` rows are unchanged. Within each calendar
year x Complex x Type, every fleet in a group must have one row for each
of the same timesteps, or no rows so that a `Fleet = NA` total covers
the combined fleet.

- `"TAC"` rows must share `TACType` and `TACUnit`. `Mean` is the sum of
  the fleets' means and `CV` is \\\sqrt{\sum_f (CV_f \cdot Mean_f)^2} /
  \sum_f Mean_f\\, the CV of a sum of independent draws. `Max` is the
  sum of the fleets' bounds, where a fleet with `CV = NA`/`0` or
  `Mean = 0` is bounded by its `Mean`, and is `NA` if any other fleet
  has no bound.

- Relative `"Effort"` rows (`EffType = "Rel"`) must have the same
  `Mean`, `CV` and `Max` for every fleet, and are kept as a single row.

- Absolute `"Effort"` rows cannot be combined, since effort units depend
  on each fleet's catchability.

Rows that cannot be combined are an error. In that case, set
`InterimAdvice(OM) <- NULL` before combining and supply rows for the new
fleet afterwards.
