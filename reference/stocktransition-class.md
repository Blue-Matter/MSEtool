# The `stocktransition` S4 Class

The `stocktransition` object defines an age- or length-dependent
reclassification of individuals from one stock's numbers-at-age
bookkeeping into another's, e.g. sequential hermaphroditism
(protogynous/protandrous sex change), or any other ontogenetic-stage or
stock-of-origin transition modelled as separate
[stock](https://msetool.openmse.com/reference/stock-class.md) objects.

## Details

Only raw numbers-at-age move between stocks; weight, maturity, natural
mortality, and selectivity are all functions of (age, year, area, stock)
applied fresh to whatever `Number` is present, so a transitioned
individual is indistinguishable from one that started life in the `To`
stock. Constructed via
[`Herm()`](https://msetool.openmse.com/reference/Herm.md).

## Slots

- `From`:

  `character(1)` or `numeric(1)`. Source stock, specified by stock name
  (`character`) or 1-based integer index (`numeric`).

- `To`:

  `character(1)` or `numeric(1)`. Destination stock, specified by stock
  name (`character`) or 1-based integer index (`numeric`).

- `Frac`:

  `array` or `NULL`. Cumulative "fraction remaining in `From` by age"
  curve - `[sim, age]` or `[sim, age, year]`, values in `[0, 1]`. This
  is *not* transitioned/mover fraction: it starts near `1` (almost no
  one has transitioned yet) and decreases toward `0` as age increases
  (nearly everyone has transitioned out of `From` by the oldest ages).
  Converted internally to a per-age hazard rate applied each year. In a
  plus group the hazard applies every year to the whole plus group; see
  *Transition in the Plus Group* in
  [`Herm()`](https://msetool.openmse.com/reference/Herm.md). Populated
  from `FracAtLength` during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md) when
  `FracAtLength` is used.

- `FracAtLength`:

  `array`, `numeric`, or `NULL`. Cumulative "fraction remaining in
  `From` by length" curve - a numeric vector of length
  `length(Classes)`, or an array with named dimensions `Sim`, `Class`,
  and `Year`, values in `[0, 1]`. Converted to `Frac` with the
  age-length key (`Length@ALK`) of the `From` stock during
  [`Populate()`](https://msetool.openmse.com/reference/Populate.md),
  replacing any existing values in `Frac`. See *Length-Based
  Transitions* in
  [`Herm()`](https://msetool.openmse.com/reference/Herm.md).

- `Classes`:

  `numeric` or `NULL`. Lower bounds of the length bins for
  `FracAtLength`. Defaults to `Length@Classes` of the `From` stock when
  `NULL`. Values in `FracAtLength` are evaluated at bin midpoints.

- `Misc`:

  `list`. Reserved for additional information or user-defined
  extensions. Not used internally.

## See also

[`Herm()`](https://msetool.openmse.com/reference/Herm.md)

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
[`OMControl`](https://msetool.openmse.com/reference/OMControl.md),
[`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md),
[`SeasonalSpatialOM`](https://msetool.openmse.com/reference/SeasonalSpatialOM.md),
[`SingleStockOM`](https://msetool.openmse.com/reference/SingleStockOM.md),
[`StockTargeting()`](https://msetool.openmse.com/reference/StockTargeting.md),
[`TwoFleetOM`](https://msetool.openmse.com/reference/TwoFleetOM.md),
[`om-class`](https://msetool.openmse.com/reference/om-class.md)
