# Extract Surplus Production Model Estimates from an MSE

Collects the estimates made by
[`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md)
in every management cycle of a projection, alongside the operating model
values for comparison.

## Usage

``` r
SPEstimates(MSE, MPs = NULL, Type = c("Summary", "Indices"))
```

## Arguments

- MSE:

  An [mse](https://msetool.openmse.com/reference/mse-class.md) object.

- MPs:

  Character vector of MP names. `NULL` (default) uses every MP that
  stored
  [`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md)
  estimates.

- Type:

  Character. `'Summary'` (default) or `'Indices'`.

## Value

For `Type = 'Indices'`, a `data.frame` with one row per MP, simulation,
stock (complex), management cycle (`AdviceYear`), and index, with the
columns of `Indices` described in
[`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md)
(Details, Diagnostics).

For `Type = 'Summary'`, a `data.frame` with one row per MP, simulation,
stock (complex), and management cycle: `AdviceYear`, `LastDataYear`,
`Converged`, `Fallback`, the estimated `B_BMSY` (biomass at the start of
the year after the last data year relative to `BMSY`) and `F_FMSY` (in
the last data year), `BAdvice_BMSY`, `MSY`, `FMSY`, `FAdvice`, `Advice`
(the TAC or relative effort before allocation), `Message`, and the
operating model values `OM_B_BMSY` and `OM_F_FMSY` for the same years
(`NA` where not available, e.g. for a complex of several stocks).

Estimates are only available for MPs run with `Diagnostics = 'min'` or
`'full'`.

## See also

[`SurplusProduction()`](https://msetool.openmse.com/reference/SurplusProduction.md),
[`Log()`](https://msetool.openmse.com/reference/Log.md),
[`B_BMSY()`](https://msetool.openmse.com/reference/relative_ref.md),
[`F_FMSY()`](https://msetool.openmse.com/reference/relative_ref.md)

## Examples

``` r
# \donttest{
Hist <- Simulate(SingleStockOM, nSim = 2)
#> ── `Simulate()` · OM Single Stock - Single Fleet · 2 sims ──────────────────────
#> ✔ Populated OM [727ms]
#> ✔ Initialized hist object [525ms]
#> ✔ Calculated equilibrium unfished conditions [502ms]
#> ✔ Calculated dynamic unfished conditions [25ms]
#> ✔ Optimized catchability (q) for final depletion [50ms]
#> ✔ Calculated MSY reference points [128ms]
#> ✔ Calculated historical fishery dynamics [7ms]
#> ✔ Calculated per-recruit reference points (F0.1, Fmax, FSPR, Fmed, Fcrash) [478ms]
#> ✔ Generated historical data [39ms]
#> ✔ `Simulate()` completed [2.7s]
#> ℹ 1 assumption recorded. Use `Log(hist)` to view.
MSE  <- Project(Hist, MPs = list(SP = SurplusProduction))
#> ── `Project()` · OM Single Stock - Single Fleet · 2 sims · 1 MP ────────────────
#> ✔ Prepared projections [91ms]
#> ✔ [1/1] SP [4.0s]
#> ✔ `Project()` completed [4.1s]
#> ! 3 warnings, 1 assumption recorded. Use `Log(mse)` to view.
Est  <- SPEstimates(MSE)

# fraction of management cycles with advice set by `OnFail`, by MP
aggregate(Fallback ~ MP, data = Est, FUN = mean)
#>   MP  Fallback
#> 1 SP 0.2166667

# reasons the fit was not used
table(Est$Message[Est$Fallback])
#> 
#>                            Model fit failed: Estimate at a parameter bound 
#>                                                                          3 
#> Model fit failed: Estimated distance to the optimum 0.0018 exceeds GradTol 
#>                                                                          1 
#>                            Model fit failed: Hessian not positive definite 
#>                                                                          9 

# estimated vs operating model stock status
plot(Est$OM_B_BMSY, Est$B_BMSY, xlab = 'OM B/BMSY', ylab = 'Estimated B/BMSY')
abline(0, 1)

# }
```
