# Years in Which the Management Procedures Are Active

The calendar years of the projection period in which the management
procedures (MPs) are active (from `OM@MPStartYear`), or a window of
them, for the `Years` argument of the
[PM](https://msetool.openmse.com/reference/PM.md) functions.

## Usage

``` r
PMYears(object, Window = c("all", "first", "last", "middle"), n = 10, Skip = 0)
```

## Arguments

- object:

  An [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md), or
  [mse](https://msetool.openmse.com/reference/mse-class.md) object, or a
  `list` of [mse](https://msetool.openmse.com/reference/mse-class.md)
  objects (the first is used).

- Window:

  Character. The window of years: `"all"` (default), `"first"`,
  `"last"`, or `"middle"`. See Details.

- n:

  Integer. The number of years of the `"first"`, `"last"`, and
  `"middle"` windows. Default `10`.

- Skip:

  Integer. The number of years to drop from the start before applying
  `Window`. Default `0`.

## Value

A numeric vector of calendar years.

## Details

The years are the complete calendar years of the projection period from
`OM@MPStartYear` (all projection years if `MPStartYear` is `NULL`). The
first `Skip` years are dropped, and `Window` selects:

- `"all"`: all the years.

- `"first"`: the first `n` years.

- `"last"`: the last `n` years.

- `"middle"`: the years between the first `n` and the last `n` years.

## See also

[PM](https://msetool.openmse.com/reference/PM.md)

openMSE Technical Manual: [Choosing the Evaluation
Years](https://docs.openmse.com/results-performance-metrics.html#sec-performance-years)

## Examples

``` r
# \donttest{
MSE <- runMSE(SingleStockOM, MPs = ExampleMPs(), nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [768ms]
#> ✔ Initialized hist object [557ms]
#> ✔ Calculated equilibrium unfished conditions [561ms]
#> ✔ Calculated dynamic unfished conditions [30ms]
#> ✔ Optimized catchability (q) for final depletion [93ms]
#> ✔ Calculated MSY reference points [111ms]
#> ✔ Calculated historical fishery dynamics [8ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [610ms]
#> ✔ Generated historical data [72ms]
#> ✔ `Simulate()` completed [3.1s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 3 MPs ───────────────
#> ✔ Prepared projections [146ms]
#> ✔ [1/3] CurrentEffort [1.6s]
#> ✔ [2/3] CurrentCatch [1.5s]
#> ✔ [3/3] AverageCatch [1.5s]
#> ✔ `Project()` completed [5.0s]
#> ! 2 warnings, 1 assumption recorded. Use `Log(mse)` to view.
PMYears(MSE)                      # all years the MPs are active
#>  [1] 2027 2028 2029 2030 2031 2032 2033 2034 2035 2036 2037 2038 2039 2040 2041
#> [16] 2042 2043 2044 2045 2046 2047 2048 2049 2050 2051 2052 2053 2054 2055 2056
PMYears(MSE, 'first', n = 10)     # the first 10
#>  [1] 2027 2028 2029 2030 2031 2032 2033 2034 2035 2036
PMYears(MSE, 'middle', n = 10)    # between the first 10 and the last 10
#>  [1] 2037 2038 2039 2040 2041 2042 2043 2044 2045 2046
PMYears(MSE, 'last', n = 1)       # the terminal year
#> [1] 2056
PMYears(MSE, Skip = 5)            # all but the first 5
#>  [1] 2032 2033 2034 2035 2036 2037 2038 2039 2040 2041 2042 2043 2044 2045 2046
#> [16] 2047 2048 2049 2050 2051 2052 2053 2054 2055 2056
PM_Status(MSE, Years = PMYears(MSE, 'last', n = 15))
#> 
#> ── A `?MSEtool::pm-class()` Object ──
#> 
#> `Name`: "Status"
#> `Caption`: "P(SBiomass > SBiomassMSY & F < FMSY), complex-level"
#> `Ref`: 1
#> `MPs`: "AverageCatch", "CurrentCatch", and "CurrentEffort"
#> `Years`: "2042 - 2056 (15)"
#> 
#> Stock x MP mean:
#>                         MP
#> Stock                    AverageCatch CurrentCatch CurrentEffort
#>   Example Albacore Stock          0.5          0.5           0.5
# }
```
