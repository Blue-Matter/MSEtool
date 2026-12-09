# Standardize fishing effort across stocks for each fleet

For a multi-stock operating model, effort for a given fleet must be
identical across stocks. When stocks have been specified with differing
effort trajectories (e.g. derived from stock-specific estimated Fs),
this function standardizes effort to the geometric mean across **active
stocks** (those with positive effort) at each time step, and
back-calculates stock-fleet targeting weights that preserve effective
fishing mortality.

## Usage

``` r
StandardizeEffort(
  OM,
  populate = TRUE,
  fit_stock_targeting = TRUE,
  generate_stock_targeting = TRUE,
  record_assumption = TRUE
)
```

## Arguments

- OM:

  An operating model object
  ([om](https://msetool.openmse.com/reference/om-class.md)).

- populate:

  `logical(1)`. Populate `OM` at beginning of call? Used internally.
  Default `TRUE`.

- fit_stock_targeting:

  `logical(1)`. Run
  [`FitStockTargeting()`](https://msetool.openmse.com/reference/FitStockTargeting.md)
  after standardizing? Default `TRUE`.

- generate_stock_targeting:

  `logical(1)`. Run
  [`GenerateStockTargeting()`](https://msetool.openmse.com/reference/GenerateStockTargeting.md)
  after fitting? Default `TRUE`. Ignored (with a warning) if
  `fit_stock_targeting = FALSE`, since
  [`GenerateStockTargeting()`](https://msetool.openmse.com/reference/GenerateStockTargeting.md)
  requires fitted targeting parameters.

- record_assumption:

  `logical(1)`. Record the effort-standardization as an `"assumption"`
  in `OM@Log`? Default `TRUE`. Set `FALSE` when the differing per-stock
  effort is structural to how `OM` was built (e.g. a sex-structured
  [`ImportSS()`](https://msetool.openmse.com/reference/ImportSS.md)
  model, where per-sex effort naturally differs due to sex-specific
  selectivity) rather than an unexpected input.

## Value

The input `OM` object with:

- `Fleet[[st]][[fl]]@Effort@Effort` set to the geometric mean effort
  over active stocks for **all stocks** in each fleet where effort
  differed across any stock.

- `OM@StockTargeting@Targeting` populated with back-calculated targeting
  weights \\\delta\_{s,f,t}\\. Over active stocks at each time step, the
  weights have geometric mean 1 (equivalently, their logs sum to zero).
  Inactive stocks receive weight 0.

## Details

For each fleet `fl`, year `t`, and simulation `i`, the standardized
effort is the geometric mean of stock-specific effort over stocks with
positive effort at that time step:

\$\$ E\_{f,t} = \exp\\\left( \frac{1}{\|\mathcal{A}\_{f,t}\|} \sum\_{s
\in \mathcal{A}\_{f,t}} \log E\_{s,f,t} \right) \$\$

where \\\mathcal{A}\_{f,t} = \\s : E\_{s,f,t} \> 0\\\\ is the set of
active stocks for fleet \\f\\ at time \\t\\.

The targeting weight for each stock is then:

\$\$ \delta\_{s,f,t} = \frac{E\_{s,f,t}}{E\_{f,t}} \$\$

so that effective fishing mortality is conserved:

\$\$ E\_{f,t} \times \delta\_{s,f,t} \times q\_{s,f} = E\_{s,f,t} \times
q\_{s,f} = F\_{s,f,t} \$\$

By construction, the targeting weights have geometric mean 1 over active
stocks at each time step — equivalently, the log-targeting deviations
sum to zero:

\$\$ \sum\_{s \in \mathcal{A}\_{f,t}} \log \delta\_{s,f,t} = 0 \$\$

Inactive stocks (\\E\_{s,f,t} = 0\\) receive targeting weight
\\\delta\_{s,f,t} = 0\\.

These targeting weights are stored in `OM@StockTargeting@Targeting` and
are subsequently used by
[`FitStockTargeting()`](https://msetool.openmse.com/reference/FitStockTargeting.md)
to estimate the historical covariance of log-targeting deviations.

If populated, the effort `Distribution` array must be identical across
stocks for each fleet. The function returns `OM` unchanged if
`nStock == 1` (any pre-existing `StockTargeting` data is also cleared in
this case, as it is not meaningful for single-stock models).

## See also

[`FitStockTargeting()`](https://msetool.openmse.com/reference/FitStockTargeting.md),
[`GenerateStockTargeting()`](https://msetool.openmse.com/reference/GenerateStockTargeting.md)

openMSE Technical Manual: [Stock
Targeting](https://docs.openmse.com/tech-stock-targeting.html)

## Examples

``` r
# \donttest{
OM_standardized <- StandardizeEffort(MultiStockOM)
# Inspect back-calculated targeting
OM_standardized@StockTargeting@Targeting
#> , , Fleet = AsympExFleet, Year = 2007
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = DomeExFleet, Year = 2007
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = AsympExFleet, Year = 2008
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = DomeExFleet, Year = 2008
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = AsympExFleet, Year = 2009
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = DomeExFleet, Year = 2009
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = AsympExFleet, Year = 2010
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = DomeExFleet, Year = 2010
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = AsympExFleet, Year = 2011
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = DomeExFleet, Year = 2011
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = AsympExFleet, Year = 2012
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = DomeExFleet, Year = 2012
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = AsympExFleet, Year = 2013
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = DomeExFleet, Year = 2013
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = AsympExFleet, Year = 2014
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = DomeExFleet, Year = 2014
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = AsympExFleet, Year = 2015
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = DomeExFleet, Year = 2015
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = AsympExFleet, Year = 2016
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = DomeExFleet, Year = 2016
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = AsympExFleet, Year = 2017
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = DomeExFleet, Year = 2017
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = AsympExFleet, Year = 2018
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = DomeExFleet, Year = 2018
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = AsympExFleet, Year = 2019
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = DomeExFleet, Year = 2019
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = AsympExFleet, Year = 2020
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = DomeExFleet, Year = 2020
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = AsympExFleet, Year = 2021
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = DomeExFleet, Year = 2021
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = AsympExFleet, Year = 2022
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = DomeExFleet, Year = 2022
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = AsympExFleet, Year = 2023
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = DomeExFleet, Year = 2023
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = AsympExFleet, Year = 2024
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = DomeExFleet, Year = 2024
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = AsympExFleet, Year = 2025
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = DomeExFleet, Year = 2025
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = AsympExFleet, Year = 2026
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
#> , , Fleet = DomeExFleet, Year = 2026
#> 
#>    Stock
#> Sim Example Albacore Stock Example Butterfish Stock
#>   1                      1                        1
#> 
# }
```
