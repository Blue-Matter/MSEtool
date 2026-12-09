# Extract or Assign Catch Time Series

`Interactions()`, `Landings()`, `Discards()`, and `Removals()` extract
total interactions (encounters), retained landings, dead discards, and
removals (landings + dead discards) respectively.

## Usage

``` r
Interactions(
  object,
  df = TRUE,
  byAge = FALSE,
  byArea = FALSE,
  byFleet = FALSE,
  Reduce = TRUE,
  IncYear = FALSE,
  Extend = FALSE,
  silent = TRUE
)

Landings(
  object,
  df = TRUE,
  byAge = FALSE,
  bySize = FALSE,
  byArea = FALSE,
  byFleet = TRUE,
  byStock = FALSE,
  Reduce = TRUE,
  IncYear = FALSE,
  Extend = FALSE,
  silent = TRUE
)

Landings(x) <- value

Discards(
  object,
  df = TRUE,
  byAge = FALSE,
  bySize = FALSE,
  byArea = FALSE,
  byFleet = TRUE,
  byStock = FALSE,
  Reduce = TRUE,
  IncYear = FALSE,
  Extend = FALSE,
  silent = TRUE
)

Discards(x) <- value

Removals(
  object,
  df = TRUE,
  byAge = FALSE,
  bySize = FALSE,
  byArea = FALSE,
  byFleet = TRUE,
  Reduce = TRUE,
  IncYear = FALSE,
  Extend = FALSE,
  silent = TRUE
)
```

## Arguments

- object:

  A [hist](https://msetool.openmse.com/reference/hist-class.md),
  [mse](https://msetool.openmse.com/reference/mse-class.md),
  [obs](https://msetool.openmse.com/reference/obs-class.md), or
  [data](https://msetool.openmse.com/reference/data-class.md) object, or
  a list of [data](https://msetool.openmse.com/reference/data-class.md)
  objects. `Landings()` and `Removals()` also accept a
  [reference](https://msetool.openmse.com/reference/reference-class.md)
  object, and return its `Landings` or `Removals` slot.

- df:

  Logical. Applies to
  [hist](https://msetool.openmse.com/reference/hist-class.md) and
  [mse](https://msetool.openmse.com/reference/mse-class.md) objects
  only. If `FALSE` the raw array slot is returned. If `TRUE` (default) a
  tidy `data.frame` is returned. Ignored for
  [obs](https://msetool.openmse.com/reference/obs-class.md) and
  [data](https://msetool.openmse.com/reference/data-class.md) objects.

- byAge:

  Logical. If `TRUE` the data frame retains the `Age` dimension.
  Otherwise values are summed over ages. Mutually exclusive with
  `bySize`. Applies to
  [hist](https://msetool.openmse.com/reference/hist-class.md) and
  [mse](https://msetool.openmse.com/reference/mse-class.md) objects
  only.

- byArea:

  Logical. If `TRUE` the data frame retains the `Area` dimension.
  Otherwise values are summed over areas. For
  [data](https://msetool.openmse.com/reference/data-class.md) objects,
  `TRUE` keeps the `Area` dimension of data held by area (see
  [data](https://msetool.openmse.com/reference/data-class.md)) and adds
  an `Area` column to composition data frames; `FALSE` returns the
  values summed over areas.

- byFleet:

  Logical. If `TRUE` (default for `Landings()` and `Discards()`) the
  data frame retains the `Fleet` dimension. Otherwise values are summed
  over fleets. Applies to
  [hist](https://msetool.openmse.com/reference/hist-class.md) and
  [mse](https://msetool.openmse.com/reference/mse-class.md) objects
  only. When `bySize = TRUE`, fleets are not required to share a
  size-class grid (see
  [compdata](https://msetool.openmse.com/reference/compdata-class.md));
  `byFleet = FALSE` raises an error if a stock's fleets don't all share
  the exact same classes, rather than silently summing incompatible
  bins.

- Reduce:

  Logical. If `TRUE` (default) simulation dimensions are reduced using
  [`ReduceDims()`](https://msetool.openmse.com/reference/ReduceDims.md)
  before conversion to a data frame. Applies to
  [hist](https://msetool.openmse.com/reference/hist-class.md) and
  [mse](https://msetool.openmse.com/reference/mse-class.md) objects
  only.

- IncYear:

  Logical. Passed to
  [`ReduceDims()`](https://msetool.openmse.com/reference/ReduceDims.md);
  controls whether the year dimension is retained during reduction.
  Default `FALSE`. Applies to
  [hist](https://msetool.openmse.com/reference/hist-class.md) and
  [mse](https://msetool.openmse.com/reference/mse-class.md) objects
  only.

- Extend:

  Logical. If `TRUE`, rows sharing one value across every simulation
  (e.g. the historical period, or any deterministic quantity – see
  `Reduce`/[`ReduceDims()`](https://msetool.openmse.com/reference/ReduceDims.md))
  are broadcast to all `nSim` simulations via
  [`ExtendSims()`](https://msetool.openmse.com/reference/Extend.md),
  rather than appearing once with `Sim = 1`. Default `FALSE`. Applies to
  [hist](https://msetool.openmse.com/reference/hist-class.md) and
  [mse](https://msetool.openmse.com/reference/mse-class.md) objects
  only.

- silent:

  Logical. If `FALSE` and `Extend = FALSE`, emits a message when the
  returned data frame has rows sharing one value across every
  simulation, pointing at `Extend = TRUE`. Default `TRUE`. Applies to
  [hist](https://msetool.openmse.com/reference/hist-class.md) and
  [mse](https://msetool.openmse.com/reference/mse-class.md) objects
  only.

- bySize:

  Logical. If `TRUE` the data frame retains the `Size` (length-bin)
  dimension using the `*AtSize` slots. Otherwise values are summed over
  size classes. Mutually exclusive with `byAge`. Not available for
  `Interactions()`. Applies to
  [hist](https://msetool.openmse.com/reference/hist-class.md) and
  [mse](https://msetool.openmse.com/reference/mse-class.md) objects
  only.

- byStock:

  Logical. For
  [data](https://msetool.openmse.com/reference/data-class.md) objects.
  If `TRUE`, data held by stock (see
  [data](https://msetool.openmse.com/reference/data-class.md)) are
  returned separately: the catch slot as a list named by stock, or
  compositions with a `Stock` column. If `FALSE` (default), the catch of
  the complex and its stocks is summed by fleet, and composition counts
  are summed (age compositions by age; a fleet's size compositions must
  have the same classes in every element).

- x:

  An [obs](https://msetool.openmse.com/reference/obs-class.md) or
  [data](https://msetool.openmse.com/reference/data-class.md) object.

- value:

  A [catchobs](https://msetool.openmse.com/reference/catchobs-class.md)
  object (when `x` is
  [obs](https://msetool.openmse.com/reference/obs-class.md)) or a
  [catchdata](https://msetool.openmse.com/reference/catchdata-class.md)
  object (when `x` is
  [data](https://msetool.openmse.com/reference/data-class.md)) to
  assign.

## Value

- For [obs](https://msetool.openmse.com/reference/obs-class.md): the
  [catchobs](https://msetool.openmse.com/reference/catchobs-class.md)
  object stored in the `Landings` or `Discards` slot.

- For [data](https://msetool.openmse.com/reference/data-class.md) with
  `byAge = FALSE` and `bySize = FALSE`: the
  [catchdata](https://msetool.openmse.com/reference/catchdata-class.md)
  object stored in the `Landings` or `Discards` slot.

- For [data](https://msetool.openmse.com/reference/data-class.md) with
  `byAge = TRUE` or `bySize = TRUE`: a tidy `data.frame` with columns
  `Year`, `Fleet`, `Age` or `Class`, `Value`, and `Variable`.

- For [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [mse](https://msetool.openmse.com/reference/mse-class.md) with
  `df = FALSE`: the raw array slot (`Interactions`, `Landings`, or
  `Discards`).

- For [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [mse](https://msetool.openmse.com/reference/mse-class.md) with
  `df = TRUE`: a tidy `data.frame` with columns `Sim`, `Stock`, `Year`,
  `Period`, `MP` (MSE only), and optionally `Age`, `Size`, `Area`,
  and/or `Fleet`, plus `Value`, `Variable`, and `Units`. `Units` is a
  biomass unit label (e.g. `"kg"`, `"t"`) when the values are in units
  of biomass, or the stock's `SRR@Units` scaling factor (e.g. `1`,
  `1000`) when the values are in units of numbers (see Details).

- Assignment forms return `x` with the named slot replaced by `value`.

## Details

`Discards` always means dead discards: fish that are caught, released,
and die from discard mortality (see
[`DiscardMortality()`](https://msetool.openmse.com/reference/DiscardMortality.md)).
Fish released alive are counted in `Interactions` but not in `Discards`.
This applies to the simulated output, to the data generated by the
observation model, and to observed data in the `Discards`,
`DiscardsAtAge`, and `DiscardsAtSize` slots of a
[data](https://msetool.openmse.com/reference/data-class.md) object.

When called on a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object, the
functions return simulated catch arrays or tidy data frames as described
below.

When called on an
[obs](https://msetool.openmse.com/reference/obs-class.md) object,
`Landings()`/`Discards()` always return the corresponding
[catchobs](https://msetool.openmse.com/reference/catchobs-class.md) slot
directly (the observation error structure, not simulated values),
regardless of any other argument.

When called on a
[data](https://msetool.openmse.com/reference/data-class.md) object,
`Landings()`/`Discards()` return the corresponding
[catchdata](https://msetool.openmse.com/reference/catchdata-class.md)
slot directly (the observed or simulated values) when neither `byAge`
nor `bySize` is `TRUE`. When `byAge = TRUE` or `bySize = TRUE`, they
instead return a tidy `data.frame` built from the corresponding
`*AtAge`/`*AtSize`
[compdata](https://msetool.openmse.com/reference/compdata-class.md)
slot, with columns `Year`, `Fleet`, `Age` or `Class`, `Value`, and
`Variable` (no `Sim`, `Stock`, `Period`, or `MP`, since a `data` object
is a single realization); `df` is not meaningful in that case and is
ignored. For `*AtSize`, fleets are not required to share a size-class
grid (see
[compdata](https://msetool.openmse.com/reference/compdata-class.md));
`byFleet = FALSE` raises an error if the object's fleets don't all share
the exact same classes, the same as for
[hist](https://msetool.openmse.com/reference/hist-class.md)/[mse](https://msetool.openmse.com/reference/mse-class.md)
objects.

The assignment forms `Landings<-` and `Discards<-` replace the
corresponding slot of an
[obs](https://msetool.openmse.com/reference/obs-class.md) or
[data](https://msetool.openmse.com/reference/data-class.md) object.

When `byAge = FALSE` or `bySize = FALSE` for
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) objects, the
catch data are in units of biomass (`N x Weight`), where `Weight` is the
fleet-specific weight-at-age schedule from
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md).
[`Biomass()`](https://msetool.openmse.com/reference/bio_timeseries.md)
uses the stock's mean weight-at-age from
[`Stock()`](https://msetool.openmse.com/reference/Stock.md). A fleet
that selects the larger fish within an age class has a higher
weight-at-age than the stock mean, so at high fishing mortality the
removals in a time step can exceed the biomass at the start of that
step. When `byAge = TRUE` or `bySize = TRUE` the values are in units of
numbers. When `byArea = TRUE` the values are always in units of numbers.

When applied to an
[mse](https://msetool.openmse.com/reference/mse-class.md) object the
historical and projection periods are row-bound and labelled via the
`Period` column; historical rows carry `MP = "Historical"`.

## See also

openMSE Technical Manual: [An Example
MSE](https://docs.openmse.com/start-example-mse.html),
[Catch](https://docs.openmse.com/tech-historical.html#sec-tech-historical-catch)

## Examples

``` r
# \donttest{
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [711ms]
#> ✔ Initialized hist object [498ms]
#> ✔ Calculated equilibrium unfished conditions [481ms]
#> ✔ Calculated dynamic unfished conditions [25ms]
#> ✔ Optimized catchability (q) for final depletion [49ms]
#> ✔ Calculated MSY reference points [127ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [471ms]
#> ✔ Generated historical data [39ms]
#> ✔ `Simulate()` completed [2.6s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
MSE <- Project(Hist, 'CurrentEffort')
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 1 MP ────────────────
#> ✔ Prepared projections [103ms]
#> ✔ [1/1] CurrentEffort [1.1s]
#> ✔ `Project()` completed [1.3s]
#> ℹ 1 assumption recorded. Use `Log(mse)` to view.

# Tidy data frames
Interactions(Hist)
#> # A tibble: 40 × 7
#>      Sim Stock                   Year Period     Value Variable     Units
#>    <dbl> <ord>                  <dbl> <chr>      <dbl> <chr>        <chr>
#>  1     1 Example Albacore Stock  2007 Historical    0  Interactions t    
#>  2     1 Example Albacore Stock  2008 Historical 1064. Interactions t    
#>  3     1 Example Albacore Stock  2009 Historical 1857. Interactions t    
#>  4     1 Example Albacore Stock  2010 Historical 2158. Interactions t    
#>  5     1 Example Albacore Stock  2011 Historical 2316. Interactions t    
#>  6     1 Example Albacore Stock  2012 Historical 2635. Interactions t    
#>  7     1 Example Albacore Stock  2013 Historical 2787. Interactions t    
#>  8     1 Example Albacore Stock  2014 Historical 2414. Interactions t    
#>  9     1 Example Albacore Stock  2015 Historical 2185. Interactions t    
#> 10     1 Example Albacore Stock  2016 Historical 2365. Interactions t    
#> # ℹ 30 more rows
Landings(MSE)
#> # A tibble: 100 × 9
#>      Sim Stock                   Year Period    Fleet Value Variable Units MP   
#>    <dbl> <ord>                  <dbl> <chr>     <ord> <dbl> <chr>    <chr> <chr>
#>  1     1 Example Albacore Stock  2007 Historic… Asym…    0  Landings t     Hist…
#>  2     1 Example Albacore Stock  2008 Historic… Asym… 1064. Landings t     Hist…
#>  3     1 Example Albacore Stock  2009 Historic… Asym… 1857. Landings t     Hist…
#>  4     1 Example Albacore Stock  2010 Historic… Asym… 2158. Landings t     Hist…
#>  5     1 Example Albacore Stock  2011 Historic… Asym… 2316. Landings t     Hist…
#>  6     1 Example Albacore Stock  2012 Historic… Asym… 2635. Landings t     Hist…
#>  7     1 Example Albacore Stock  2013 Historic… Asym… 2787. Landings t     Hist…
#>  8     1 Example Albacore Stock  2014 Historic… Asym… 2414. Landings t     Hist…
#>  9     1 Example Albacore Stock  2015 Historic… Asym… 2185. Landings t     Hist…
#> 10     1 Example Albacore Stock  2016 Historic… Asym… 2365. Landings t     Hist…
#> # ℹ 90 more rows
Discards(MSE)
#> # A tibble: 50 × 9
#>      Sim Stock                   Year Period    Fleet Value Variable Units MP   
#>    <dbl> <ord>                  <dbl> <chr>     <ord> <dbl> <chr>    <chr> <chr>
#>  1     1 Example Albacore Stock  2007 Historic… Asym…     0 Discards t     Hist…
#>  2     1 Example Albacore Stock  2008 Historic… Asym…     0 Discards t     Hist…
#>  3     1 Example Albacore Stock  2009 Historic… Asym…     0 Discards t     Hist…
#>  4     1 Example Albacore Stock  2010 Historic… Asym…     0 Discards t     Hist…
#>  5     1 Example Albacore Stock  2011 Historic… Asym…     0 Discards t     Hist…
#>  6     1 Example Albacore Stock  2012 Historic… Asym…     0 Discards t     Hist…
#>  7     1 Example Albacore Stock  2013 Historic… Asym…     0 Discards t     Hist…
#>  8     1 Example Albacore Stock  2014 Historic… Asym…     0 Discards t     Hist…
#>  9     1 Example Albacore Stock  2015 Historic… Asym…     0 Discards t     Hist…
#> 10     1 Example Albacore Stock  2016 Historic… Asym…     0 Discards t     Hist…
#> # ℹ 40 more rows
Removals(MSE)
#> # A tibble: 100 × 9
#>      Sim Stock                   Year Period    Fleet Units MP    Value Variable
#>    <dbl> <ord>                  <dbl> <chr>     <ord> <chr> <chr> <dbl> <chr>   
#>  1     1 Example Albacore Stock  2007 Historic… Asym… t     Hist…    0  Removals
#>  2     1 Example Albacore Stock  2008 Historic… Asym… t     Hist… 1064. Removals
#>  3     1 Example Albacore Stock  2009 Historic… Asym… t     Hist… 1857. Removals
#>  4     1 Example Albacore Stock  2010 Historic… Asym… t     Hist… 2158. Removals
#>  5     1 Example Albacore Stock  2011 Historic… Asym… t     Hist… 2316. Removals
#>  6     1 Example Albacore Stock  2012 Historic… Asym… t     Hist… 2635. Removals
#>  7     1 Example Albacore Stock  2013 Historic… Asym… t     Hist… 2787. Removals
#>  8     1 Example Albacore Stock  2014 Historic… Asym… t     Hist… 2414. Removals
#>  9     1 Example Albacore Stock  2015 Historic… Asym… t     Hist… 2185. Removals
#> 10     1 Example Albacore Stock  2016 Historic… Asym… t     Hist… 2365. Removals
#> # ℹ 90 more rows

# Retain fleet, age, and area structure
Landings(MSE, byFleet = TRUE, byAge = TRUE, byArea = TRUE)
#> # A tibble: 4,200 × 11
#>      Sim Stock          Year Period   Age Fleet  Area Value Variable Units MP   
#>    <dbl> <chr>         <dbl> <chr>  <dbl> <ord> <dbl> <dbl> <chr>    <dbl> <chr>
#>  1     1 Example Alba…  2007 Histo…     0 Asym…     1     0 Landings  1000 Hist…
#>  2     1 Example Alba…  2007 Histo…     0 Asym…     2     0 Landings  1000 Hist…
#>  3     1 Example Alba…  2007 Histo…     1 Asym…     1     0 Landings  1000 Hist…
#>  4     1 Example Alba…  2007 Histo…     1 Asym…     2     0 Landings  1000 Hist…
#>  5     1 Example Alba…  2007 Histo…     2 Asym…     1     0 Landings  1000 Hist…
#>  6     1 Example Alba…  2007 Histo…     2 Asym…     2     0 Landings  1000 Hist…
#>  7     1 Example Alba…  2007 Histo…     3 Asym…     1     0 Landings  1000 Hist…
#>  8     1 Example Alba…  2007 Histo…     3 Asym…     2     0 Landings  1000 Hist…
#>  9     1 Example Alba…  2007 Histo…     4 Asym…     1     0 Landings  1000 Hist…
#> 10     1 Example Alba…  2007 Histo…     4 Asym…     2     0 Landings  1000 Hist…
#> # ℹ 4,190 more rows

# Direct slot access for obs and data objects
obs <- Obs(Landings = CatchObs(CV = 0.2))
Landings(obs)
#> 
#> ── A  `?MSEtool::catchobs-class()` Object ──
#> 
#> `CV`: 0.2
#> `Error`: not specified
#> `Bias`: not specified
#> `Years`: not specified
#> `Units`: not specified
#> `Ref`: not specified
#> `DataCV`: not specified
#> `ByArea`: FALSE
Landings(obs) <- CatchObs(CV = 0.3)
# }
```
