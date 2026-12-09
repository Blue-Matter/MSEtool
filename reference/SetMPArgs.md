# Set Argument Values of a Management Procedure

Returns a copy of a management procedure (MP) with new default values
for some of its arguments, e.g. to define a variant of a built-in MP
with different settings.

## Usage

``` r
SetMPArgs(MP, ...)
```

## Arguments

- MP:

  An MP function (class `mp` or `mmp`), or the name of one.

- ...:

  Named argument values. Each name must be an argument of `MP` (unless
  `MP` has a `...` argument). A value of `NULL` sets that argument's
  default to `NULL`.

## Value

A function of the same class as `MP`.

## See also

[`Project()`](https://msetool.openmse.com/reference/Project.md),
[`TuneMP()`](https://msetool.openmse.com/reference/TuneMP.md)

## Examples

``` r
IR5 <- SetMPArgs(IndexRate, CalibYears = 5, Smooth = FALSE)
formals(IR5)$CalibYears
#> [1] 5

# \donttest{
OM <- SingleStockOM
pYear(OM) <- 10
Hist <- Simulate(OM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [716ms]
#> ✔ Initialized hist object [544ms]
#> ✔ Calculated equilibrium unfished conditions [483ms]
#> ✔ Calculated dynamic unfished conditions [27ms]
#> ✔ Optimized catchability (q) for final depletion [58ms]
#> ✔ Calculated MSY reference points [99ms]
#> ✔ Calculated historical fishery dynamics [8ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [480ms]
#> ✔ Generated historical data [43ms]
#> ✔ `Simulate()` completed [2.7s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
MSE <- Project(Hist, MPs = list(IR5 = IR5, IR2 = IndexRate))
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 2 MPs ───────────────
#> ✔ Prepared projections [83ms]
#> ✔ [1/2] IR5 [548ms]
#> ✔ [2/2] IR2 [599ms]
#> ✔ `Project()` completed [1.4s]
#> ℹ 1 assumption recorded. Use `Log(mse)` to view.
# }
```
