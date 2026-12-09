# Extract Number-at-Age time series

Returns the number of individuals (abundance) from a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object, either
as a list of length
[`nStock()`](https://msetool.openmse.com/reference/Dimensions.md) or a
`data.frame`.

## Usage

``` r
Number(object, df = TRUE, byAge = FALSE, byArea = FALSE)
```

## Arguments

- object:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- df:

  Logical. If `FALSE` (default) the raw array slot is returned. If
  `TRUE` (default) a tidy `data.frame` is returned.

- byAge:

  Logical. If `TRUE` the data frame retains the `Age` dimension rather
  than summing over ages. Ignored when `df = FALSE`.

- byArea:

  Logical. If `TRUE` the data frame retains the `Area` dimension rather
  than summing over areas. Ignored when `df = FALSE`.

## Value

- `df = FALSE` — the raw `Number` array slot (list of arrays, one per
  stock).

- `df = TRUE` — a `data.frame` (subclass `"number.df"`) with columns
  `Sim`, `Stock`, `Year`, `Period`, `MP` (MSE only), and optionally
  `Age` / `Area`, plus `Value`, `Variable`, and `Units`.

## See also

[`Biomass()`](https://msetool.openmse.com/reference/bio_timeseries.md),
[`SBiomass()`](https://msetool.openmse.com/reference/bio_timeseries.md),
[`SProduction()`](https://msetool.openmse.com/reference/bio_timeseries.md)

openMSE Technical Manual: [An Example
MSE](https://docs.openmse.com/start-example-mse.html)

## Examples

``` r
# \donttest{
Hist <- Simulate(SingleStockOM)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 8 sims ──────────────────────
#> ✔ Populated OM [703ms]
#> ✔ Initialized hist object [59ms]
#> ✔ Calculated equilibrium unfished conditions [39ms]
#> ✔ Calculated dynamic unfished conditions [43ms]
#> ✔ Optimized catchability (q) for final depletion [239ms]
#> ✔ Calculated MSY reference points [392ms]
#> ✔ Calculated historical fishery dynamics [10ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [480ms]
#> ✔ Generated historical data [208ms]
#> ✔ `Simulate()` completed [2.4s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
Number(Hist)
#> # A tibble: 160 × 7
#>      Sim Stock                   Year Period     Value Variable Units
#>    <dbl> <ord>                  <dbl> <chr>      <dbl> <chr>    <dbl>
#>  1     1 Example Albacore Stock  2007 Historical 3262. Number    1000
#>  2     1 Example Albacore Stock  2008 Historical 3297. Number    1000
#>  3     1 Example Albacore Stock  2009 Historical 3102. Number    1000
#>  4     1 Example Albacore Stock  2010 Historical 3019. Number    1000
#>  5     1 Example Albacore Stock  2011 Historical 2806. Number    1000
#>  6     1 Example Albacore Stock  2012 Historical 2505. Number    1000
#>  7     1 Example Albacore Stock  2013 Historical 2497. Number    1000
#>  8     1 Example Albacore Stock  2014 Historical 2522. Number    1000
#>  9     1 Example Albacore Stock  2015 Historical 2477. Number    1000
#> 10     1 Example Albacore Stock  2016 Historical 2061. Number    1000
#> # ℹ 150 more rows
Number(Hist, byAge = TRUE)
#> # A tibble: 3,360 × 8
#>      Sim Stock                   Year Period       Age Value Variable Units
#>    <dbl> <ord>                  <dbl> <chr>      <dbl> <dbl> <chr>    <dbl>
#>  1     1 Example Albacore Stock  2007 Historical     0 953.  Number    1000
#>  2     1 Example Albacore Stock  2007 Historical     1 769.  Number    1000
#>  3     1 Example Albacore Stock  2007 Historical     2 624.  Number    1000
#>  4     1 Example Albacore Stock  2007 Historical     3 336.  Number    1000
#>  5     1 Example Albacore Stock  2007 Historical     4 206.  Number    1000
#>  6     1 Example Albacore Stock  2007 Historical     5 124.  Number    1000
#>  7     1 Example Albacore Stock  2007 Historical     6  92.1 Number    1000
#>  8     1 Example Albacore Stock  2007 Historical     7  51.1 Number    1000
#>  9     1 Example Albacore Stock  2007 Historical     8  45.7 Number    1000
#> 10     1 Example Albacore Stock  2007 Historical     9  18.3 Number    1000
#> # ℹ 3,350 more rows
Number(Hist, byAge = TRUE, byArea = TRUE)
#> # A tibble: 6,720 × 9
#>      Sim Stock                   Year Period      Age  Area Value Variable Units
#>    <dbl> <ord>                  <dbl> <chr>     <dbl> <dbl> <dbl> <chr>    <dbl>
#>  1     1 Example Albacore Stock  2007 Historic…     0     1  94.8 Number    1000
#>  2     1 Example Albacore Stock  2007 Historic…     0     2 858.  Number    1000
#>  3     1 Example Albacore Stock  2007 Historic…     1     1  76.5 Number    1000
#>  4     1 Example Albacore Stock  2007 Historic…     1     2 693.  Number    1000
#>  5     1 Example Albacore Stock  2007 Historic…     2     1  62.0 Number    1000
#>  6     1 Example Albacore Stock  2007 Historic…     2     2 562.  Number    1000
#>  7     1 Example Albacore Stock  2007 Historic…     3     1  33.4 Number    1000
#>  8     1 Example Albacore Stock  2007 Historic…     3     2 302.  Number    1000
#>  9     1 Example Albacore Stock  2007 Historic…     4     1  20.4 Number    1000
#> 10     1 Example Albacore Stock  2007 Historic…     4     2 185.  Number    1000
#> # ℹ 6,710 more rows
# }
```
