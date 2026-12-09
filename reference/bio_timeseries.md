# Extract Biological Time Series

`Biomass()`, `SBiomass()`, and `SProduction()` extract total biomass,
spawning biomass, and spawning production, respectively, from a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object.
`VBiomass()` extracts vulnerable biomass (biomass weighted by fleet
selectivity/retention).

## Usage

``` r
Biomass(
  object,
  df = TRUE,
  byAge = FALSE,
  byArea = FALSE,
  Reduce = TRUE,
  IncYear = FALSE,
  Extend = FALSE,
  silent = TRUE
)

SBiomass(
  object,
  df = TRUE,
  byAge = FALSE,
  byArea = FALSE,
  Reduce = TRUE,
  IncYear = FALSE,
  Extend = FALSE,
  silent = TRUE
)

SProduction(
  object,
  df = TRUE,
  byAge = FALSE,
  byArea = FALSE,
  Reduce = TRUE,
  IncYear = FALSE,
  Extend = FALSE,
  silent = TRUE
)

VBiomass(
  object,
  df = TRUE,
  byFleet = TRUE,
  type = c("Removals", "Landings"),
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

- df:

  Logical. If `FALSE` the raw array slot is returned. If `TRUE`
  (default) a tidy `data.frame` is returned.

- byAge:

  Logical. If `TRUE` the data frame retains the `Age` dimension. Values
  are derived by multiplying numbers-at-age by the relevant biological
  schedule before optionally summing over age. Ignored when
  `df = FALSE`. Not applicable to `VBiomass()`.

- byArea:

  Logical. If `TRUE` the data frame retains the `Area` dimension.
  Ignored when `df = FALSE`. Not applicable to `VBiomass()`.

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

- byFleet:

  Logical. `VBiomass()` only. If `TRUE` (default) the data frame retains
  the `Fleet` dimension. Otherwise values are summed over fleets.

- type:

  Character. `VBiomass()` only. `"Removals"` (default) weights biomass
  by `Selectivity x (Retention + (1 - Retention) x DiscardMortality)`
  (i.e. fish that die from the encounter, whether landed or discarded).
  `"Landings"` weights by `Selectivity x Retention` only.

## Value

- `df = FALSE` — the raw array slot (`Biomass`, `SBiomass`, or
  `SProduction`); for `VBiomass()`, for
  [hist](https://msetool.openmse.com/reference/hist-class.md) a numeric
  array `Sim x Stock x Fleet x Year`, or for
  [mse](https://msetool.openmse.com/reference/mse-class.md) a named list
  (`Historical` plus one element per MP) of such arrays.

- `df = TRUE` — a tidy `data.frame` with columns `Sim`, `Stock`, `Year`,
  `Period`, `MP` (MSE only), and optionally `Age` / `Area` (`Fleet` for
  `VBiomass()`), plus `Value`, `Variable`, and `Units` (`VBiomass()`
  omits `Units`).

## Details

`Biomass()` uses the stock's mean weight-at-age. Catches use each
fleet's weight-at-age (see
[`Removals()`](https://msetool.openmse.com/reference/catch_timeseries.md)),
so removals in a time step can exceed `Biomass()` at high fishing
mortality.

When applied to an
[mse](https://msetool.openmse.com/reference/mse-class.md) object the
historical and projection periods are row-bound and labelled via the
`Period` column; historical rows carry `MP = "Historical"`.

## See also

[`Number()`](https://msetool.openmse.com/reference/Number.md),
[`ExtendSims()`](https://msetool.openmse.com/reference/Extend.md)

openMSE Technical Manual: [An Example
MSE](https://docs.openmse.com/start-example-mse.html)

## Examples

``` r
# \donttest{
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [690ms]
#> ✔ Initialized hist object [496ms]
#> ✔ Calculated equilibrium unfished conditions [474ms]
#> ✔ Calculated dynamic unfished conditions [25ms]
#> ✔ Optimized catchability (q) for final depletion [49ms]
#> ✔ Calculated MSY reference points [121ms]
#> ✔ Calculated historical fishery dynamics [6ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [462ms]
#> ✔ Generated historical data [38ms]
#> ✔ `Simulate()` completed [2.6s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
MSE <- Project(Hist, 'CurrentEffort')
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 1 MP ────────────────
#> ✔ Prepared projections [99ms]
#> ✔ [1/1] CurrentEffort [1.1s]
#> ✔ `Project()` completed [1.2s]
#> ℹ 1 assumption recorded. Use `Log(mse)` to view.

# Tidy data frames
Biomass(Hist, df = TRUE)
#> # A tibble: 40 × 7
#>      Sim Stock                   Year Period      Value Variable Units
#>    <dbl> <ord>                  <dbl> <chr>       <dbl> <chr>    <chr>
#>  1     1 Example Albacore Stock  2007 Historical 15495. Biomass  t    
#>  2     1 Example Albacore Stock  2008 Historical 15735. Biomass  t    
#>  3     1 Example Albacore Stock  2009 Historical 14873. Biomass  t    
#>  4     1 Example Albacore Stock  2010 Historical 13386. Biomass  t    
#>  5     1 Example Albacore Stock  2011 Historical 11818. Biomass  t    
#>  6     1 Example Albacore Stock  2012 Historical 10247. Biomass  t    
#>  7     1 Example Albacore Stock  2013 Historical  8602. Biomass  t    
#>  8     1 Example Albacore Stock  2014 Historical  7167. Biomass  t    
#>  9     1 Example Albacore Stock  2015 Historical  6383. Biomass  t    
#> 10     1 Example Albacore Stock  2016 Historical  5783. Biomass  t    
#> # ℹ 30 more rows
Biomass(MSE,  df = TRUE)
#> # A tibble: 100 × 8
#>      Sim Stock                   Year Period      Value Variable Units MP       
#>    <dbl> <ord>                  <dbl> <chr>       <dbl> <chr>    <chr> <chr>    
#>  1     1 Example Albacore Stock  2007 Historical 15495. Biomass  t     Historic…
#>  2     1 Example Albacore Stock  2008 Historical 15735. Biomass  t     Historic…
#>  3     1 Example Albacore Stock  2009 Historical 14873. Biomass  t     Historic…
#>  4     1 Example Albacore Stock  2010 Historical 13386. Biomass  t     Historic…
#>  5     1 Example Albacore Stock  2011 Historical 11818. Biomass  t     Historic…
#>  6     1 Example Albacore Stock  2012 Historical 10247. Biomass  t     Historic…
#>  7     1 Example Albacore Stock  2013 Historical  8602. Biomass  t     Historic…
#>  8     1 Example Albacore Stock  2014 Historical  7167. Biomass  t     Historic…
#>  9     1 Example Albacore Stock  2015 Historical  6383. Biomass  t     Historic…
#> 10     1 Example Albacore Stock  2016 Historical  5783. Biomass  t     Historic…
#> # ℹ 90 more rows

# Retain age and area structure
Biomass(MSE, df = TRUE, byAge = TRUE, byArea = TRUE)
#> # A tibble: 8,400 × 10
#>      Sim Stock               Year Period   Age  Area  Value Variable Units MP   
#>    <dbl> <ord>              <dbl> <chr>  <dbl> <dbl>  <dbl> <chr>    <chr> <chr>
#>  1     1 Example Albacore …  2007 Histo…     0     1   43.6 Biomass  t     Hist…
#>  2     1 Example Albacore …  2007 Histo…     0     2  395.  Biomass  t     Hist…
#>  3     1 Example Albacore …  2007 Histo…     1     1  135.  Biomass  t     Hist…
#>  4     1 Example Albacore …  2007 Histo…     1     2 1220.  Biomass  t     Hist…
#>  5     1 Example Albacore …  2007 Histo…     2     1  243.  Biomass  t     Hist…
#>  6     1 Example Albacore …  2007 Histo…     2     2 2198.  Biomass  t     Hist…
#>  7     1 Example Albacore …  2007 Histo…     3     1  224.  Biomass  t     Hist…
#>  8     1 Example Albacore …  2007 Histo…     3     2 2025.  Biomass  t     Hist…
#>  9     1 Example Albacore …  2007 Histo…     4     1  202.  Biomass  t     Hist…
#> 10     1 Example Albacore …  2007 Histo…     4     2 1828.  Biomass  t     Hist…
#> # ℹ 8,390 more rows

# Spawning biomass and production follow the same structure
SBiomass(MSE, df = TRUE, byAge = TRUE)
#> # A tibble: 4,200 × 9
#>      Sim Stock                   Year Period    Age   Value Variable Units MP   
#>    <dbl> <ord>                  <dbl> <chr>   <dbl>   <dbl> <chr>    <chr> <chr>
#>  1     1 Example Albacore Stock  2007 Histor…     0 1.06e-4 SBiomass t     Hist…
#>  2     1 Example Albacore Stock  2007 Histor…     1 5.08e-2 SBiomass t     Hist…
#>  3     1 Example Albacore Stock  2007 Histor…     2 6.36e+0 SBiomass t     Hist…
#>  4     1 Example Albacore Stock  2007 Histor…     3 1.50e+2 SBiomass t     Hist…
#>  5     1 Example Albacore Stock  2007 Histor…     4 6.29e+2 SBiomass t     Hist…
#>  6     1 Example Albacore Stock  2007 Histor…     5 9.57e+2 SBiomass t     Hist…
#>  7     1 Example Albacore Stock  2007 Histor…     6 1.17e+3 SBiomass t     Hist…
#>  8     1 Example Albacore Stock  2007 Histor…     7 8.77e+2 SBiomass t     Hist…
#>  9     1 Example Albacore Stock  2007 Histor…     8 9.60e+2 SBiomass t     Hist…
#> 10     1 Example Albacore Stock  2007 Histor…     9 4.42e+2 SBiomass t     Hist…
#> # ℹ 4,190 more rows
SProduction(MSE, df = TRUE, byArea = TRUE)
#> # A tibble: 400 × 9
#>      Sim Stock                   Year Period     Area Value Variable Units MP   
#>    <dbl> <ord>                  <dbl> <chr>     <dbl> <dbl> <chr>    <chr> <chr>
#>  1     1 Example Albacore Stock  2007 Historic…     1  646. SProduc… eggs… Hist…
#>  2     1 Example Albacore Stock  2007 Historic…     2 5854. SProduc… eggs… Hist…
#>  3     1 Example Albacore Stock  2008 Historic…     1  666. SProduc… eggs… Hist…
#>  4     1 Example Albacore Stock  2008 Historic…     2 6034. SProduc… eggs… Hist…
#>  5     1 Example Albacore Stock  2009 Historic…     1  647. SProduc… eggs… Hist…
#>  6     1 Example Albacore Stock  2009 Historic…     2 5855. SProduc… eggs… Hist…
#>  7     1 Example Albacore Stock  2010 Historic…     1  582. SProduc… eggs… Hist…
#>  8     1 Example Albacore Stock  2010 Historic…     2 5263. SProduc… eggs… Hist…
#>  9     1 Example Albacore Stock  2011 Historic…     1  491. SProduc… eggs… Hist…
#> 10     1 Example Albacore Stock  2011 Historic…     2 4427. SProduc… eggs… Hist…
#> # ℹ 390 more rows
# }
```
