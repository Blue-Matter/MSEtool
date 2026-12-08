# Convert Between Steepness and Alpha-Beta SRR Parameters

Converts `BevertonHolt` and `Ricker` stock-recruitment parameters
between the steepness parameterisation (steepness and `R0`) and the
alpha-beta parameterisation, given the unfished spawning production per
recruit `phi0`.

## Usage

``` r
SRRSteepness(alpha, beta, phi0, Model = c("BevertonHolt", "Ricker"))

SRRAlphaBeta(h, R0, phi0, Model = c("BevertonHolt", "Ricker"))
```

## Arguments

- alpha:

  Recruits per unit of spawning production at low spawning production
  (slope at the origin).

- beta:

  Density-dependence parameter, in units of 1/spawning production.

- phi0:

  Unfished spawning production per recruit, e.g., from
  [`CalcSPR0()`](https://msetool.openmse.com/reference/CalcSPR0.md).

- Model:

  `"BevertonHolt"` or `"Ricker"`.

- h:

  Steepness: `h` for `BevertonHolt`, `hR` for `Ricker`.

- R0:

  Unfished equilibrium recruitment.

## Value

`SRRSteepness()`: a named list with elements `h` (`hR` for `Ricker`) and
`R0`.

`SRRAlphaBeta()`: a named list with elements `alpha` and `beta`.

## Details

Beverton-Holt: \\R = \alpha S / (1 + \beta S)\\, with \\h = \alpha\phi_0
/ (4 + \alpha\phi_0)\\ and \\R_0 = (\alpha\phi_0 - 1) / (\beta\phi_0)\\.

Ricker: \\R = \alpha S e^{-\beta S}\\, with \\h_R = (\alpha\phi_0)^{0.8}
/ 5\\ and \\R_0 = \log(\alpha\phi_0) / (\beta\phi_0)\\.

Both require \\\alpha\phi_0 \> 1\\; otherwise the stock cannot persist
in the absence of fishing.

Arguments are vectorised and recycled.

## See also

[`SRR()`](https://msetool.openmse.com/reference/SRR.md),
[`SRRModels()`](https://msetool.openmse.com/reference/SRRModels.md),
[`CalcSPR0()`](https://msetool.openmse.com/reference/CalcSPR0.md)

openMSE Technical Manual:
[Stock-Recruitment](https://docs.openmse.com/tech-life-history.html#sec-tech-srr)

## Examples

``` r
ab <- SRRAlphaBeta(h = 0.7, R0 = 1000, phi0 = 2.5)
ab
#> $alpha
#> [1] 3.733333
#> 
#> $beta
#> [1] 0.003333333
#> 
SRRSteepness(ab$alpha, ab$beta, phi0 = 2.5)
#> $h
#> [1] 0.7
#> 
#> $R0
#> [1] 1000
#> 

# Specify a Beverton-Holt SRR directly with alpha and beta
SRR(Pars = list(alpha = ab$alpha, beta = ab$beta), Model = "BevertonHolt")
#> 
#> ── A  `?MSEtool::srr-class()` Object ──
#> 
#> `Pars`:
#> → "alpha": 3.73333333333333
#> → "beta": 0.00333333333333333
#> `Model`: `?MSEtool::BevertonHolt()`
#> 
#> `R0`: not specified
#> `SD`: not specified
#> `AC`: not specified
#> `SPFrom`: not specified
#> `ShareSPFrom`: TRUE
#> `TruncSD`: 3
#> 
#> `RecDevInit`: not specified
#> `RecDevHist`: not specified
#> `RecDevProj`: not specified
#> `SpawnTimeFrac`: 0
#> `SpawnLag`: not specified
#> `RelRecFun`: not specified
#> `Units`: 1
```
