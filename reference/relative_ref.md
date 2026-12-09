# Biomass and Fishing Mortality Relative to Reference Points

Extract time series of biomass, spawning biomass, spawning production,
or fishing mortality expressed as a fraction of an unfished or MSY
reference level.

## Usage

``` r
B_B0(
  object,
  type = c("Equilibrium", "Dynamic"),
  df = TRUE,
  Reduce = TRUE,
  IncYear = FALSE,
  Extend = FALSE,
  silent = TRUE
)

SB_SB0(
  object,
  type = c("Equilibrium", "Dynamic"),
  df = TRUE,
  Reduce = TRUE,
  IncYear = FALSE,
  Extend = FALSE,
  silent = TRUE
)

SP_SP0(
  object,
  type = c("Equilibrium", "Dynamic"),
  df = TRUE,
  Reduce = TRUE,
  IncYear = FALSE,
  Extend = FALSE,
  silent = TRUE
)

B_BMSY(
  object,
  df = TRUE,
  Reduce = TRUE,
  IncYear = FALSE,
  Extend = FALSE,
  silent = TRUE
)

SB_SBMSY(
  object,
  df = TRUE,
  Reduce = TRUE,
  IncYear = FALSE,
  Extend = FALSE,
  silent = TRUE
)

SP_SPMSY(
  object,
  df = TRUE,
  Reduce = TRUE,
  IncYear = FALSE,
  Extend = FALSE,
  silent = TRUE
)

F_FMSY(
  object,
  df = TRUE,
  Reduce = TRUE,
  IncYear = FALSE,
  Extend = FALSE,
  silent = TRUE
)
```

## Arguments

- object:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- type:

  Character. One of `'Equilibrium'` or `'Dynamic'`. Controls which
  unfished baseline is used. See
  [`B0()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
  for details. Only applies to the `*_*0` family.

- df:

  Logical. If `FALSE` returns the raw ratio array. If `TRUE` (default)
  returns a tidy `data.frame`.

- Reduce:

  Logical. If `TRUE` (default) simulation dimensions are reduced using
  [`ReduceDims()`](https://msetool.openmse.com/reference/ReduceDims.md)
  before conversion to a data frame.

- IncYear:

  Logical. Passed to
  [`ReduceDims()`](https://msetool.openmse.com/reference/ReduceDims.md);
  controls whether the year dimension is retained during reduction.
  Default `FALSE`.

- Extend:

  Logical. If `TRUE`, rows sharing one value across every simulation
  (e.g. the historical period, or any deterministic quantity – see
  `Reduce`/[`ReduceDims()`](https://msetool.openmse.com/reference/ReduceDims.md))
  are broadcast to all `nSim` simulations via
  [`ExtendSims()`](https://msetool.openmse.com/reference/Extend.md),
  rather than appearing once with `Sim = 1`. Default `FALSE`. Ignored
  when `df = FALSE`.

- silent:

  Logical. If `FALSE` and `Extend = FALSE`, emits a message when the
  returned data frame has rows sharing one value across every
  simulation, pointing at `Extend = TRUE`. Default `TRUE`. Ignored when
  `df = FALSE`.

## Value

- `df = FALSE`: a numeric array of ratios with dimensions
  `Sim × Stock × Year`.

- `df = TRUE`: a tidy `data.frame` with columns `Sim`, `Stock`, `Year`,
  `Period`, `MP` (MSE only), `Value`, `Variable`.

## Details

`B_B0()`, `SB_SB0()`, and `SP_SP0()` divide the time series by the
corresponding unfished level (`type = 'Equilibrium'` or `'Dynamic'`).
`B_BMSY()`, `SB_SBMSY()`, and `SP_SPMSY()` divide by the corresponding
MSY reference point. `F_FMSY()` divides the apical fishing mortality of
the fleet total by `FMSY`: the fishing mortality-at-age of fish killed
by the gear is averaged over areas (weighted by numbers-at-age) and
summed over fleets, and the numerator is its maximum over ages.

When applied to an
[mse](https://msetool.openmse.com/reference/mse-class.md) object the
historical and projection periods are row-bound and labelled via the
`Period` column; historical rows carry `MP = "Historical"`.

Dynamic unfished levels are calculated for every historical and
projection year (see
[`CalcUnfished_Dynamic()`](https://msetool.openmse.com/reference/CalcUnfished_Dynamic.md)).
For the projection period of an
[mse](https://msetool.openmse.com/reference/mse-class.md) object, a
reference level available only for historical years, such as an MSY
reference point, is extended to cover projection years by repeating the
value from the last historical year. In seasonal models, each projection
time step uses the value from the same season of the last historical
year.

### Seasonal models

In seasonal models (`Seasons > 1`) the MSY reference points are annual
quantities, so `B_BMSY()`, `SB_SBMSY()`, `SP_SPMSY()`, and `F_FMSY()`
return one value per complete calendar year, with `Year` holding the
calendar year:

- `F_FMSY()`: fishing mortality-at-age of the fleet total summed over
  the seasons of each calendar year, then the maximum over ages, the
  same annual basis as `FMSY` (see
  [`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md)).

- `B_BMSY()`, `SB_SBMSY()`, `SP_SPMSY()`: biomass or spawning production
  in the reference season(s) of each calendar year (see
  [`RefSeason()`](https://msetool.openmse.com/reference/RefSeason.md)),
  the same snapshot used for `BMSY`, `SBMSY`, and `SPMSY`.

`B_B0()`, `SB_SB0()`, and `SP_SP0()` are reported per time step. The
per-time-step series are available from
[`Biomass()`](https://msetool.openmse.com/reference/bio_timeseries.md),
[`SBiomass()`](https://msetool.openmse.com/reference/bio_timeseries.md),
[`SProduction()`](https://msetool.openmse.com/reference/bio_timeseries.md),
and [`FDead()`](https://msetool.openmse.com/reference/F_timeseries.md).

`FMSY` is a single "apical fishing mortality" optimised jointly across
all stocks in a complex (see
[`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md)) – there
is no separate `FMSY` for an individual stock within a multi-stock
complex. `F_FMSY()` therefore reports its ratio at the *complex* level
(`OM@Complexes`), not the stock level: the numerator is the controlling
(maximum) realised apical F across the stocks in each complex – the same
quantity [`CalcMSY()`](https://msetool.openmse.com/reference/CalcMSY.md)
itself optimises against – divided by that complex's `FMSY`. For a
complex containing a single stock this is identical to the stock's own
F/FMSY. The `Stock` column of the returned `data.frame` (and dimension
of the `df = FALSE` array) holds complex names, matching the convention
already used for `FMSY` in
[refpointsMSY](https://msetool.openmse.com/reference/refpointsMSY-class.md).

## See also

[`Biomass()`](https://msetool.openmse.com/reference/bio_timeseries.md),
[`B0()`](https://msetool.openmse.com/reference/RefPoint-accessors.md),
[`BMSY()`](https://msetool.openmse.com/reference/RefPoint-accessors.md),
[`FDead()`](https://msetool.openmse.com/reference/F_timeseries.md),
[`FMSY()`](https://msetool.openmse.com/reference/RefPoint-accessors.md),
[`ExtendSims()`](https://msetool.openmse.com/reference/Extend.md)

openMSE Technical Manual: [An Example
MSE](https://docs.openmse.com/start-example-mse.html), [Depletion and
Stock
Status](https://docs.openmse.com/tech-reference-points.html#sec-tech-refpoints-depletion)

## Examples

``` r
# \donttest{
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [716ms]
#> ✔ Initialized hist object [552ms]
#> ✔ Calculated equilibrium unfished conditions [493ms]
#> ✔ Calculated dynamic unfished conditions [29ms]
#> ✔ Optimized catchability (q) for final depletion [89ms]
#> ✔ Calculated MSY reference points [106ms]
#> ✔ Calculated historical fishery dynamics [8ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [536ms]
#> ✔ Generated historical data [40ms]
#> ✔ `Simulate()` completed [2.8s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
B_B0(Hist)
#> # A tibble: 40 × 6
#>      Sim Stock                   Year Period     Value Variable
#>    <dbl> <ord>                  <dbl> <chr>      <dbl> <chr>   
#>  1     1 Example Albacore Stock  2007 Historical 1.08  B_B0    
#>  2     1 Example Albacore Stock  2008 Historical 1.10  B_B0    
#>  3     1 Example Albacore Stock  2009 Historical 1.04  B_B0    
#>  4     1 Example Albacore Stock  2010 Historical 0.935 B_B0    
#>  5     1 Example Albacore Stock  2011 Historical 0.826 B_B0    
#>  6     1 Example Albacore Stock  2012 Historical 0.716 B_B0    
#>  7     1 Example Albacore Stock  2013 Historical 0.601 B_B0    
#>  8     1 Example Albacore Stock  2014 Historical 0.501 B_B0    
#>  9     1 Example Albacore Stock  2015 Historical 0.446 B_B0    
#> 10     1 Example Albacore Stock  2016 Historical 0.404 B_B0    
#> # ℹ 30 more rows
SB_SB0(Hist, type = 'Dynamic')
#> # A tibble: 40 × 6
#>      Sim Stock                   Year Period     Value Variable
#>    <dbl> <ord>                  <dbl> <chr>      <dbl> <chr>   
#>  1     1 Example Albacore Stock  2007 Historical 1     SB_SB0  
#>  2     1 Example Albacore Stock  2008 Historical 1     SB_SB0  
#>  3     1 Example Albacore Stock  2009 Historical 0.927 SB_SB0  
#>  4     1 Example Albacore Stock  2010 Historical 0.804 SB_SB0  
#>  5     1 Example Albacore Stock  2011 Historical 0.669 SB_SB0  
#>  6     1 Example Albacore Stock  2012 Historical 0.538 SB_SB0  
#>  7     1 Example Albacore Stock  2013 Historical 0.408 SB_SB0  
#>  8     1 Example Albacore Stock  2014 Historical 0.287 SB_SB0  
#>  9     1 Example Albacore Stock  2015 Historical 0.202 SB_SB0  
#> 10     1 Example Albacore Stock  2016 Historical 0.148 SB_SB0  
#> # ℹ 30 more rows
F_FMSY(Hist)
#> # A tibble: 40 × 6
#>      Sim Stock                   Year Period     Value Variable
#>    <dbl> <ord>                  <dbl> <chr>      <dbl> <chr>   
#>  1     1 Example Albacore Stock  2007 Historical 0     F_FMSY  
#>  2     1 Example Albacore Stock  2008 Historical 0.255 F_FMSY  
#>  3     1 Example Albacore Stock  2009 Historical 0.489 F_FMSY  
#>  4     1 Example Albacore Stock  2010 Historical 0.650 F_FMSY  
#>  5     1 Example Albacore Stock  2011 Historical 0.819 F_FMSY  
#>  6     1 Example Albacore Stock  2012 Historical 1.12  F_FMSY  
#>  7     1 Example Albacore Stock  2013 Historical 1.51  F_FMSY  
#>  8     1 Example Albacore Stock  2014 Historical 1.69  F_FMSY  
#>  9     1 Example Albacore Stock  2015 Historical 1.78  F_FMSY  
#> 10     1 Example Albacore Stock  2016 Historical 2.18  F_FMSY  
#> # ℹ 30 more rows

MSE <- Project(Hist, 'CurrentEffort')
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 1 MP ────────────────
#> ✔ Prepared projections [124ms]
#> ✔ [1/1] CurrentEffort [1.2s]
#> ✔ `Project()` completed [1.4s]
#> ℹ 1 assumption recorded. Use `Log(mse)` to view.
B_BMSY(MSE, df = TRUE)
#> # A tibble: 100 × 7
#>      Sim Stock                   Year Period     Value Variable MP        
#>    <dbl> <ord>                  <dbl> <chr>      <dbl> <chr>    <chr>     
#>  1     1 Example Albacore Stock  2007 Historical 2.61  B_BMSY   Historical
#>  2     1 Example Albacore Stock  2008 Historical 2.65  B_BMSY   Historical
#>  3     1 Example Albacore Stock  2009 Historical 2.51  B_BMSY   Historical
#>  4     1 Example Albacore Stock  2010 Historical 2.26  B_BMSY   Historical
#>  5     1 Example Albacore Stock  2011 Historical 1.99  B_BMSY   Historical
#>  6     1 Example Albacore Stock  2012 Historical 1.73  B_BMSY   Historical
#>  7     1 Example Albacore Stock  2013 Historical 1.45  B_BMSY   Historical
#>  8     1 Example Albacore Stock  2014 Historical 1.21  B_BMSY   Historical
#>  9     1 Example Albacore Stock  2015 Historical 1.08  B_BMSY   Historical
#> 10     1 Example Albacore Stock  2016 Historical 0.975 B_BMSY   Historical
#> # ℹ 90 more rows
SB_SBMSY(MSE, df = TRUE)
#> # A tibble: 100 × 7
#>      Sim Stock                   Year Period     Value Variable MP        
#>    <dbl> <ord>                  <dbl> <chr>      <dbl> <chr>    <chr>     
#>  1     1 Example Albacore Stock  2007 Historical 4.97  SB_SBMSY Historical
#>  2     1 Example Albacore Stock  2008 Historical 5.13  SB_SBMSY Historical
#>  3     1 Example Albacore Stock  2009 Historical 4.98  SB_SBMSY Historical
#>  4     1 Example Albacore Stock  2010 Historical 4.47  SB_SBMSY Historical
#>  5     1 Example Albacore Stock  2011 Historical 3.76  SB_SBMSY Historical
#>  6     1 Example Albacore Stock  2012 Historical 3.02  SB_SBMSY Historical
#>  7     1 Example Albacore Stock  2013 Historical 2.27  SB_SBMSY Historical
#>  8     1 Example Albacore Stock  2014 Historical 1.59  SB_SBMSY Historical
#>  9     1 Example Albacore Stock  2015 Historical 1.10  SB_SBMSY Historical
#> 10     1 Example Albacore Stock  2016 Historical 0.791 SB_SBMSY Historical
#> # ℹ 90 more rows
SP_SPMSY(MSE, df = TRUE)
#> # A tibble: 100 × 7
#>      Sim Stock                   Year Period     Value Variable MP        
#>    <dbl> <ord>                  <dbl> <chr>      <dbl> <chr>    <chr>     
#>  1     1 Example Albacore Stock  2007 Historical 4.97  SP_SPMSY Historical
#>  2     1 Example Albacore Stock  2008 Historical 5.13  SP_SPMSY Historical
#>  3     1 Example Albacore Stock  2009 Historical 4.98  SP_SPMSY Historical
#>  4     1 Example Albacore Stock  2010 Historical 4.47  SP_SPMSY Historical
#>  5     1 Example Albacore Stock  2011 Historical 3.76  SP_SPMSY Historical
#>  6     1 Example Albacore Stock  2012 Historical 3.02  SP_SPMSY Historical
#>  7     1 Example Albacore Stock  2013 Historical 2.27  SP_SPMSY Historical
#>  8     1 Example Albacore Stock  2014 Historical 1.59  SP_SPMSY Historical
#>  9     1 Example Albacore Stock  2015 Historical 1.10  SP_SPMSY Historical
#> 10     1 Example Albacore Stock  2016 Historical 0.791 SP_SPMSY Historical
#> # ℹ 90 more rows
F_FMSY(MSE, df = TRUE)
#> # A tibble: 100 × 7
#>      Sim Stock                   Year Period     Value Variable MP        
#>    <dbl> <ord>                  <dbl> <chr>      <dbl> <chr>    <chr>     
#>  1     1 Example Albacore Stock  2007 Historical 0     F_FMSY   Historical
#>  2     1 Example Albacore Stock  2008 Historical 0.255 F_FMSY   Historical
#>  3     1 Example Albacore Stock  2009 Historical 0.489 F_FMSY   Historical
#>  4     1 Example Albacore Stock  2010 Historical 0.650 F_FMSY   Historical
#>  5     1 Example Albacore Stock  2011 Historical 0.819 F_FMSY   Historical
#>  6     1 Example Albacore Stock  2012 Historical 1.12  F_FMSY   Historical
#>  7     1 Example Albacore Stock  2013 Historical 1.51  F_FMSY   Historical
#>  8     1 Example Albacore Stock  2014 Historical 1.69  F_FMSY   Historical
#>  9     1 Example Albacore Stock  2015 Historical 1.78  F_FMSY   Historical
#> 10     1 Example Albacore Stock  2016 Historical 2.18  F_FMSY   Historical
#> # ℹ 90 more rows
# }
```
