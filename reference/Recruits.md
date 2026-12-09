# Extract Recruitment Time Series

Returns recruitment, the number (or biomass) of individuals in the
youngest age class, from a
[hist](https://msetool.openmse.com/reference/hist-class.md) or
[mse](https://msetool.openmse.com/reference/mse-class.md) object.
Recruits are reported in the time step in which they enter the
population, so for stocks whose youngest age class is older than 0 the
values are recruits produced by spawning in an earlier year.

## Usage

``` r
Recruits(
  object,
  df = TRUE,
  Units = c("Number", "Biomass"),
  byArea = FALSE,
  Annual = FALSE,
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

  Logical. If `TRUE` (default) a tidy `data.frame` is returned. If
  `FALSE` an array is returned.

- Units:

  Character. `"Number"` (default) returns the number of recruits.
  `"Biomass"` multiplies the number of recruits by the weight-at-age of
  the youngest age class.

- byArea:

  Logical. If `TRUE` the `Area` dimension is retained. Otherwise values
  are summed over areas.

- Annual:

  Logical. For seasonal models, if `TRUE` recruitment is summed over the
  time steps of each complete calendar year and `Year` is the calendar
  year. Ignored for models with one season per year. Default `FALSE`.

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

  Logical. If `TRUE`, rows sharing one value across every simulation are
  broadcast to all `nSim` simulations via
  [`ExtendSims()`](https://msetool.openmse.com/reference/Extend.md),
  rather than appearing once with `Sim = 1`. Default `FALSE`. Ignored
  when `df = FALSE`.

- silent:

  Logical. If `FALSE` and `Extend = FALSE`, emits a message when the
  returned data frame has rows sharing one value across every
  simulation, pointing at `Extend = TRUE`. Default `TRUE`. Ignored when
  `df = FALSE`.

## Value

- `df = FALSE` — a numeric array `Sim x Stock x Year` (plus `Area` when
  `byArea = TRUE`). For
  [mse](https://msetool.openmse.com/reference/mse-class.md) objects the
  array covers the projection period and has a trailing `MP` dimension.

- `df = TRUE` — a `data.frame` (subclass `"recruits.df"`) with columns
  `Sim`, `Stock`, `Year`, `Period`, `MP` (MSE only), and optionally
  `Area`, plus `Value`, `Variable`, and `Units`.

## Details

When applied to an
[mse](https://msetool.openmse.com/reference/mse-class.md) object the
historical and projection periods are row-bound and labelled via the
`Period` column; historical rows carry `MP = "Historical"`.

## See also

[`Number()`](https://msetool.openmse.com/reference/Number.md),
[`Biomass()`](https://msetool.openmse.com/reference/bio_timeseries.md),
[`ExtendSims()`](https://msetool.openmse.com/reference/Extend.md)

## Examples

``` r
# \donttest{
Hist <- Simulate(SingleStockOM)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 8 sims ──────────────────────
#> ✔ Populated OM [717ms]
#> ✔ Initialized hist object [100ms]
#> ✔ Calculated equilibrium unfished conditions [37ms]
#> ✔ Calculated dynamic unfished conditions [43ms]
#> ✔ Optimized catchability (q) for final depletion [243ms]
#> ✔ Calculated MSY reference points [448ms]
#> ✔ Calculated historical fishery dynamics [10ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [536ms]
#> ✔ Generated historical data [150ms]
#> ✔ `Simulate()` completed [2.5s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
Recruits(Hist)
#> # A tibble: 160 × 7
#>      Sim Stock                   Year Period     Value Variable Units
#>    <dbl> <ord>                  <dbl> <chr>      <dbl> <chr>    <dbl>
#>  1     1 Example Albacore Stock  2007 Historical  953. Recruits  1000
#>  2     1 Example Albacore Stock  2008 Historical 1136. Recruits  1000
#>  3     1 Example Albacore Stock  2009 Historical 1000. Recruits  1000
#>  4     1 Example Albacore Stock  2010 Historical 1105. Recruits  1000
#>  5     1 Example Albacore Stock  2011 Historical  974. Recruits  1000
#>  6     1 Example Albacore Stock  2012 Historical  837. Recruits  1000
#>  7     1 Example Albacore Stock  2013 Historical 1067. Recruits  1000
#>  8     1 Example Albacore Stock  2014 Historical 1123. Recruits  1000
#>  9     1 Example Albacore Stock  2015 Historical 1055. Recruits  1000
#> 10     1 Example Albacore Stock  2016 Historical  678. Recruits  1000
#> # ℹ 150 more rows
Recruits(Hist, Units = 'Biomass')
#> # A tibble: 160 × 7
#>      Sim Stock                   Year Period     Value Variable Units
#>    <dbl> <ord>                  <dbl> <chr>      <dbl> <chr>    <chr>
#>  1     1 Example Albacore Stock  2007 Historical  438. Recruits t    
#>  2     1 Example Albacore Stock  2008 Historical  522. Recruits t    
#>  3     1 Example Albacore Stock  2009 Historical  460. Recruits t    
#>  4     1 Example Albacore Stock  2010 Historical  508. Recruits t    
#>  5     1 Example Albacore Stock  2011 Historical  448. Recruits t    
#>  6     1 Example Albacore Stock  2012 Historical  385. Recruits t    
#>  7     1 Example Albacore Stock  2013 Historical  491. Recruits t    
#>  8     1 Example Albacore Stock  2014 Historical  517. Recruits t    
#>  9     1 Example Albacore Stock  2015 Historical  485. Recruits t    
#> 10     1 Example Albacore Stock  2016 Historical  312. Recruits t    
#> # ℹ 150 more rows
Recruits(Hist, df = FALSE)
#> , , Year = 2007
#> 
#>    Stock
#> Sim Example Albacore Stock
#>   1               952.8980
#>   2               636.1408
#>   3               893.6908
#>   4               689.1794
#>   5               759.5294
#>   6               763.7346
#>   7              1002.3866
#>   8               954.2597
#> 
#> , , Year = 2008
#> 
#>    Stock
#> Sim Example Albacore Stock
#>   1              1136.0147
#>   2               832.4127
#>   3              1492.2114
#>   4              1269.6089
#>   5               517.2316
#>   6               759.2562
#>   7               989.5816
#>   8               949.1454
#> 
#> , , Year = 2009
#> 
#>    Stock
#> Sim Example Albacore Stock
#>   1              1000.1378
#>   2               593.7043
#>   3              1001.3326
#>   4              1393.5585
#>   5               968.3731
#>   6              1212.2438
#>   7               852.8684
#>   8               930.3241
#> 
#> , , Year = 2010
#> 
#>    Stock
#> Sim Example Albacore Stock
#>   1              1105.4960
#>   2               568.0750
#>   3              1064.6715
#>   4              1010.0658
#>   5               798.3420
#>   6              1147.8354
#>   7               840.0304
#>   8              1551.7215
#> 
#> , , Year = 2011
#> 
#>    Stock
#> Sim Example Albacore Stock
#>   1               974.4203
#>   2               737.7200
#>   3               821.1296
#>   4               974.7330
#>   5              1453.6306
#>   6               818.9482
#>   7               838.3615
#>   8              1436.9378
#> 
#> , , Year = 2012
#> 
#>    Stock
#> Sim Example Albacore Stock
#>   1               836.8578
#>   2               759.8642
#>   3               731.1298
#>   4               882.6342
#>   5               864.6773
#>   6               806.1319
#>   7               863.9235
#>   8              1261.3130
#> 
#> , , Year = 2013
#> 
#>    Stock
#> Sim Example Albacore Stock
#>   1              1067.3951
#>   2               773.7021
#>   3              1036.7805
#>   4              1135.2401
#>   5               864.7508
#>   6              1126.7097
#>   7               927.8652
#>   8              1134.9430
#> 
#> , , Year = 2014
#> 
#>    Stock
#> Sim Example Albacore Stock
#>   1              1123.3009
#>   2               659.4791
#>   3               644.4178
#>   4               834.8613
#>   5               747.4089
#>   6              1001.6714
#>   7               887.8329
#>   8              1665.2178
#> 
#> , , Year = 2015
#> 
#>    Stock
#> Sim Example Albacore Stock
#>   1              1055.3626
#>   2               821.2586
#>   3               692.0393
#>   4               547.1102
#>   5               798.6301
#>   6               714.9502
#>   7              1056.8726
#>   8              1537.5730
#> 
#> , , Year = 2016
#> 
#>    Stock
#> Sim Example Albacore Stock
#>   1               677.8081
#>   2               602.6676
#>   3               818.1369
#>   4              1543.4837
#>   5              1367.9507
#>   6               902.3737
#>   7               917.6293
#>   8              2038.7587
#> 
#> , , Year = 2017
#> 
#>    Stock
#> Sim Example Albacore Stock
#>   1               702.9353
#>   2               471.5756
#>   3               791.7114
#>   4              1255.3400
#>   5               844.3108
#>   6               964.4869
#>   7               847.4843
#>   8              1444.7295
#> 
#> , , Year = 2018
#> 
#>    Stock
#> Sim Example Albacore Stock
#>   1               557.9165
#>   2               482.6743
#>   3               748.9296
#>   4              1163.2472
#>   5              1035.7916
#>   6               976.0390
#>   7               706.3374
#>   8              1314.8153
#> 
#> , , Year = 2019
#> 
#>    Stock
#> Sim Example Albacore Stock
#>   1               454.2972
#>   2               358.2101
#>   3               989.6424
#>   4              1199.2287
#>   5               920.2998
#>   6               921.8877
#>   7               792.1545
#>   8               814.8985
#> 
#> , , Year = 2020
#> 
#>    Stock
#> Sim Example Albacore Stock
#>   1               571.7599
#>   2               334.7732
#>   3              1150.2222
#>   4               802.2233
#>   5              1205.4484
#>   6              1011.3362
#>   7               950.7010
#>   8               552.3074
#> 
#> , , Year = 2021
#> 
#>    Stock
#> Sim Example Albacore Stock
#>   1               545.9457
#>   2               396.6800
#>   3              1100.5102
#>   4              1247.2520
#>   5               956.7611
#>   6               843.7465
#>   7               840.4771
#>   8               708.8605
#> 
#> , , Year = 2022
#> 
#>    Stock
#> Sim Example Albacore Stock
#>   1               414.5834
#>   2               383.1747
#>   3              1088.1214
#>   4               855.0778
#>   5               694.8016
#>   6               706.6108
#>   7              1041.4733
#>   8               813.0913
#> 
#> , , Year = 2023
#> 
#>    Stock
#> Sim Example Albacore Stock
#>   1               348.5942
#>   2               371.0957
#>   3               776.1758
#>   4               908.8979
#>   5               892.8703
#>   6               676.8546
#>   7               871.9674
#>   8               929.7687
#> 
#> , , Year = 2024
#> 
#>    Stock
#> Sim Example Albacore Stock
#>   1               290.9976
#>   2               456.5405
#>   3               708.4851
#>   4              1257.7959
#>   5               706.1719
#>   6               663.5464
#>   7               832.0206
#>   8               584.6353
#> 
#> , , Year = 2025
#> 
#>    Stock
#> Sim Example Albacore Stock
#>   1               276.1375
#>   2               471.0215
#>   3               819.7188
#>   4               969.3140
#>   5              1031.4572
#>   6               549.4066
#>   7               762.1236
#>   8               441.3671
#> 
#> , , Year = 2026
#> 
#>    Stock
#> Sim Example Albacore Stock
#>   1               215.0234
#>   2               661.3063
#>   3               684.9108
#>   4               890.1371
#>   5               725.0943
#>   6               442.0202
#>   7               777.1779
#>   8               538.9383
#> 
# }
```
