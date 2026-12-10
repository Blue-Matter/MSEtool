# Display Log Messages

Prints any messages stored in the `Log` slot of an S4 object to the
console.

## Usage

``` r
Log(object, type = NULL)
```

## Arguments

- object:

  An S4 object with a `Log` slot. See e.g.
  [om](https://msetool.openmse.com/reference/om-class.md),
  [hist](https://msetool.openmse.com/reference/hist-class.md),
  [mse](https://msetool.openmse.com/reference/mse-class.md),
  [stock](https://msetool.openmse.com/reference/stock-class.md),
  [data](https://msetool.openmse.com/reference/data-class.md),
  [advice](https://msetool.openmse.com/reference/advice-class.md).

- type:

  Character vector. Restrict the printed sections to one or more of
  `'assumption'`, `'warning'`, `'error'`. Default `NULL` prints all
  sections.

## Value

Invisibly returns `NULL`. Called for its side effect of printing
warnings to the console.

## Details

Log entries fall into three types:

- `'assumption'`: something was inferred or auto-corrected (e.g. a
  missing value defaulted, a selectivity schedule rescaled to a maximum
  of 1) and no further action is required.

- `'warning'`: something is likely wrong with the object or its inputs
  and should be reviewed.

- `'error'`: a problem serious enough that results built from the object
  should not be trusted.

## See also

[`DeleteLogs()`](https://msetool.openmse.com/reference/DeleteLogs.md)

openMSE Technical Manual: [Checking Simulations and MSE
Results](https://docs.openmse.com/concept-diagnostics.html)

## Examples

``` r
# \donttest{
  Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [674ms]
#> ✔ Initialized hist object [528ms]
#> ✔ Calculated equilibrium unfished conditions [500ms]
#> ✔ Calculated dynamic unfished conditions [29ms]
#> ✔ Optimized catchability (q) for final depletion [61ms]
#> ✔ Calculated MSY reference points [132ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [535ms]
#> ✔ Generated historical data [44ms]
#> ✔ `Simulate()` completed [2.8s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
  Log(Hist)
#> ── Assumptions (1) ─────────────────────────────────────────────────────────────
#> ℹ CatchAtSize
#>   • No size-composition observation model or real data configured, so skipping
#>     computationally expensive generation of catch-at-size. Set
#>     `SimControl(CalcCatchAtSize = TRUE)` to force it.
  Log(Hist, type = 'error')
# }
```
