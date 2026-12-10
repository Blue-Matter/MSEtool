# Extract Fishing Mortality Time Series

`FInteract()`, `FDead()`, and `FRetain()` extract fishing mortality for
interactions (encounters), killed, and retained fish respectively, from
a [hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object.

## Usage

``` r
FInteract(
  object,
  df = TRUE,
  byAge = TRUE,
  byArea = FALSE,
  byFleet = FALSE,
  Reduce = TRUE,
  IncYear = FALSE,
  Extend = FALSE,
  silent = TRUE
)

FDead(
  object,
  df = TRUE,
  byAge = TRUE,
  byArea = FALSE,
  byFleet = FALSE,
  Reduce = TRUE,
  IncYear = FALSE,
  Extend = FALSE,
  silent = TRUE
)

FRetain(
  object,
  df = TRUE,
  byAge = TRUE,
  byArea = FALSE,
  byFleet = FALSE,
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

  Logical. If `TRUE` the data frame retains the `Age` dimension (sourced
  from the `*Area` slots, which always include `Area`). If `FALSE` the
  apical fishing mortality — the maximum over ages — is returned.
  Ignored when `df = FALSE`.

- byArea:

  Logical. If `TRUE` the `Area` dimension is retained. When
  `byAge = TRUE` area is always included regardless of this argument. If
  `FALSE`, fishing mortality-at-age is averaged over areas, weighted by
  numbers-at-age, before the apical value is taken. Ignored when
  `df = FALSE`.

- byFleet:

  Logical. If `TRUE` the `Fleet` dimension is retained. If `FALSE`
  values are summed over fleets before the apical or age-structured
  extraction. Ignored when `df = FALSE`.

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

- `df = FALSE` — the raw array slot (`FInteract`, `FDead`, or
  `FRetain`).

- `df = TRUE` — a tidy `data.frame` with columns `Sim`, `Stock`, `Year`,
  `Period`, `MP` (MSE only), and optionally `Age`, `Area`, and/or
  `Fleet`, plus `Value` and `Variable`.

## Details

When `byAge = FALSE` the apical (maximum over ages) fishing mortality
rate is returned. When `byAge = TRUE` the full age-structured array is
retained; `byArea` is always included when `byAge = TRUE`.

When applied to an
[mse](https://msetool.openmse.com/reference/mse-class.md) object the
historical and projection periods are row-bound and labelled via the
`Period` column; historical rows carry `MP = "Historical"`.

## See also

[`ExtendSims()`](https://msetool.openmse.com/reference/Extend.md)

openMSE Technical Manual: [An Example
MSE](https://docs.openmse.com/start-example-mse.html), [Fishing
Mortality](https://docs.openmse.com/tech-historical.html#sec-tech-historical-f)

## Examples

``` r
# \donttest{
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [655ms]
#> ✔ Initialized hist object [493ms]
#> ✔ Calculated equilibrium unfished conditions [449ms]
#> ✔ Calculated dynamic unfished conditions [29ms]
#> ✔ Optimized catchability (q) for final depletion [71ms]
#> ✔ Calculated MSY reference points [104ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [503ms]
#> ✔ Generated historical data [44ms]
#> ✔ `Simulate()` completed [2.6s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
MSE <- Project(Hist, 'CurrentEffort')
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 1 MP ────────────────
#> ✔ Prepared projections [96ms]
#> ✔ [1/1] CurrentEffort [1.1s]
#> ✔ `Project()` completed [1.3s]
#> ℹ 1 assumption recorded. Use `Log(mse)` to view.

# Raw array slots
FInteract(Hist)
#> # A tibble: 1,680 × 8
#>      Sim Stock                   Year Period       Age  Area Value Variable 
#>    <dbl> <chr>                  <dbl> <chr>      <dbl> <dbl> <dbl> <chr>    
#>  1     1 Example Albacore Stock  2007 Historical     0     1     0 FInteract
#>  2     1 Example Albacore Stock  2007 Historical     0     2     0 FInteract
#>  3     1 Example Albacore Stock  2007 Historical     1     1     0 FInteract
#>  4     1 Example Albacore Stock  2007 Historical     1     2     0 FInteract
#>  5     1 Example Albacore Stock  2007 Historical     2     1     0 FInteract
#>  6     1 Example Albacore Stock  2007 Historical     2     2     0 FInteract
#>  7     1 Example Albacore Stock  2007 Historical     3     1     0 FInteract
#>  8     1 Example Albacore Stock  2007 Historical     3     2     0 FInteract
#>  9     1 Example Albacore Stock  2007 Historical     4     1     0 FInteract
#> 10     1 Example Albacore Stock  2007 Historical     4     2     0 FInteract
#> # ℹ 1,670 more rows
FDead(MSE)
#> # A tibble: 4,200 × 9
#>      Sim Stock                   Year Period      Age  Area Value Variable MP   
#>    <dbl> <chr>                  <dbl> <chr>     <dbl> <dbl> <dbl> <chr>    <chr>
#>  1     1 Example Albacore Stock  2007 Historic…     0     1     0 FDead    Hist…
#>  2     1 Example Albacore Stock  2007 Historic…     0     2     0 FDead    Hist…
#>  3     1 Example Albacore Stock  2007 Historic…     1     1     0 FDead    Hist…
#>  4     1 Example Albacore Stock  2007 Historic…     1     2     0 FDead    Hist…
#>  5     1 Example Albacore Stock  2007 Historic…     2     1     0 FDead    Hist…
#>  6     1 Example Albacore Stock  2007 Historic…     2     2     0 FDead    Hist…
#>  7     1 Example Albacore Stock  2007 Historic…     3     1     0 FDead    Hist…
#>  8     1 Example Albacore Stock  2007 Historic…     3     2     0 FDead    Hist…
#>  9     1 Example Albacore Stock  2007 Historic…     4     1     0 FDead    Hist…
#> 10     1 Example Albacore Stock  2007 Historic…     4     2     0 FDead    Hist…
#> # ℹ 4,190 more rows
FRetain(MSE)
#> # A tibble: 4,200 × 9
#>      Sim Stock                   Year Period      Age  Area Value Variable MP   
#>    <dbl> <chr>                  <dbl> <chr>     <dbl> <dbl> <dbl> <chr>    <chr>
#>  1     1 Example Albacore Stock  2007 Historic…     0     1     0 FRetain  Hist…
#>  2     1 Example Albacore Stock  2007 Historic…     0     2     0 FRetain  Hist…
#>  3     1 Example Albacore Stock  2007 Historic…     1     1     0 FRetain  Hist…
#>  4     1 Example Albacore Stock  2007 Historic…     1     2     0 FRetain  Hist…
#>  5     1 Example Albacore Stock  2007 Historic…     2     1     0 FRetain  Hist…
#>  6     1 Example Albacore Stock  2007 Historic…     2     2     0 FRetain  Hist…
#>  7     1 Example Albacore Stock  2007 Historic…     3     1     0 FRetain  Hist…
#>  8     1 Example Albacore Stock  2007 Historic…     3     2     0 FRetain  Hist…
#>  9     1 Example Albacore Stock  2007 Historic…     4     1     0 FRetain  Hist…
#> 10     1 Example Albacore Stock  2007 Historic…     4     2     0 FRetain  Hist…
#> # ℹ 4,190 more rows

# Age-structured F, as a tidy data frame (area always included)
FInteract(Hist, df = TRUE)
#> # A tibble: 1,680 × 8
#>      Sim Stock                   Year Period       Age  Area Value Variable 
#>    <dbl> <chr>                  <dbl> <chr>      <dbl> <dbl> <dbl> <chr>    
#>  1     1 Example Albacore Stock  2007 Historical     0     1     0 FInteract
#>  2     1 Example Albacore Stock  2007 Historical     0     2     0 FInteract
#>  3     1 Example Albacore Stock  2007 Historical     1     1     0 FInteract
#>  4     1 Example Albacore Stock  2007 Historical     1     2     0 FInteract
#>  5     1 Example Albacore Stock  2007 Historical     2     1     0 FInteract
#>  6     1 Example Albacore Stock  2007 Historical     2     2     0 FInteract
#>  7     1 Example Albacore Stock  2007 Historical     3     1     0 FInteract
#>  8     1 Example Albacore Stock  2007 Historical     3     2     0 FInteract
#>  9     1 Example Albacore Stock  2007 Historical     4     1     0 FInteract
#> 10     1 Example Albacore Stock  2007 Historical     4     2     0 FInteract
#> # ℹ 1,670 more rows
FDead(MSE, df = TRUE)
#> # A tibble: 4,200 × 9
#>      Sim Stock                   Year Period      Age  Area Value Variable MP   
#>    <dbl> <chr>                  <dbl> <chr>     <dbl> <dbl> <dbl> <chr>    <chr>
#>  1     1 Example Albacore Stock  2007 Historic…     0     1     0 FDead    Hist…
#>  2     1 Example Albacore Stock  2007 Historic…     0     2     0 FDead    Hist…
#>  3     1 Example Albacore Stock  2007 Historic…     1     1     0 FDead    Hist…
#>  4     1 Example Albacore Stock  2007 Historic…     1     2     0 FDead    Hist…
#>  5     1 Example Albacore Stock  2007 Historic…     2     1     0 FDead    Hist…
#>  6     1 Example Albacore Stock  2007 Historic…     2     2     0 FDead    Hist…
#>  7     1 Example Albacore Stock  2007 Historic…     3     1     0 FDead    Hist…
#>  8     1 Example Albacore Stock  2007 Historic…     3     2     0 FDead    Hist…
#>  9     1 Example Albacore Stock  2007 Historic…     4     1     0 FDead    Hist…
#> 10     1 Example Albacore Stock  2007 Historic…     4     2     0 FDead    Hist…
#> # ℹ 4,190 more rows

# Apical F (max over ages)
FDead(MSE, df = TRUE, byAge = FALSE)
#> # A tibble: 100 × 7
#>      Sim Stock                   Year Period      Value Variable MP        
#>    <dbl> <ord>                  <dbl> <chr>       <dbl> <chr>    <chr>     
#>  1     1 Example Albacore Stock  2007 Historical 0      FDead    Historical
#>  2     1 Example Albacore Stock  2008 Historical 0.0758 FDead    Historical
#>  3     1 Example Albacore Stock  2009 Historical 0.145  FDead    Historical
#>  4     1 Example Albacore Stock  2010 Historical 0.193  FDead    Historical
#>  5     1 Example Albacore Stock  2011 Historical 0.243  FDead    Historical
#>  6     1 Example Albacore Stock  2012 Historical 0.332  FDead    Historical
#>  7     1 Example Albacore Stock  2013 Historical 0.449  FDead    Historical
#>  8     1 Example Albacore Stock  2014 Historical 0.501  FDead    Historical
#>  9     1 Example Albacore Stock  2015 Historical 0.529  FDead    Historical
#> 10     1 Example Albacore Stock  2016 Historical 0.645  FDead    Historical
#> # ℹ 90 more rows

# Retain fleet and area dimensions
FDead(MSE, df = TRUE, byFleet = TRUE)
#> # A tibble: 4,200 × 10
#>      Sim Stock                Year Period   Age Fleet  Area Value Variable MP   
#>    <dbl> <chr>               <dbl> <chr>  <dbl> <ord> <dbl> <dbl> <chr>    <chr>
#>  1     1 Example Albacore S…  2007 Histo…     0 Asym…     1     0 FDead    Hist…
#>  2     1 Example Albacore S…  2007 Histo…     0 Asym…     2     0 FDead    Hist…
#>  3     1 Example Albacore S…  2007 Histo…     1 Asym…     1     0 FDead    Hist…
#>  4     1 Example Albacore S…  2007 Histo…     1 Asym…     2     0 FDead    Hist…
#>  5     1 Example Albacore S…  2007 Histo…     2 Asym…     1     0 FDead    Hist…
#>  6     1 Example Albacore S…  2007 Histo…     2 Asym…     2     0 FDead    Hist…
#>  7     1 Example Albacore S…  2007 Histo…     3 Asym…     1     0 FDead    Hist…
#>  8     1 Example Albacore S…  2007 Histo…     3 Asym…     2     0 FDead    Hist…
#>  9     1 Example Albacore S…  2007 Histo…     4 Asym…     1     0 FDead    Hist…
#> 10     1 Example Albacore S…  2007 Histo…     4 Asym…     2     0 FDead    Hist…
#> # ℹ 4,190 more rows
FDead(MSE, df = TRUE, byAge = FALSE, byArea = TRUE, byFleet = TRUE)
#> # A tibble: 200 × 9
#>      Sim Stock                   Year Period   Fleet  Area  Value Variable MP   
#>    <dbl> <chr>                  <dbl> <chr>    <ord> <dbl>  <dbl> <chr>    <chr>
#>  1     1 Example Albacore Stock  2007 Histori… Asym…     1 0      FDead    Hist…
#>  2     1 Example Albacore Stock  2007 Histori… Asym…     2 0      FDead    Hist…
#>  3     1 Example Albacore Stock  2008 Histori… Asym…     1 0.0747 FDead    Hist…
#>  4     1 Example Albacore Stock  2008 Histori… Asym…     2 0.0759 FDead    Hist…
#>  5     1 Example Albacore Stock  2009 Histori… Asym…     1 0.143  FDead    Hist…
#>  6     1 Example Albacore Stock  2009 Histori… Asym…     2 0.145  FDead    Hist…
#>  7     1 Example Albacore Stock  2010 Histori… Asym…     1 0.191  FDead    Hist…
#>  8     1 Example Albacore Stock  2010 Histori… Asym…     2 0.193  FDead    Hist…
#>  9     1 Example Albacore Stock  2011 Histori… Asym…     1 0.240  FDead    Hist…
#> 10     1 Example Albacore Stock  2011 Histori… Asym…     2 0.243  FDead    Hist…
#> # ℹ 190 more rows
# }
```
