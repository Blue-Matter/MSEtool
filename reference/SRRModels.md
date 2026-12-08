# Stock–Recruitment Relationships (SRR)

Deterministic stock–recruitment and relative-recruitment models
evaluated for a single simulation and a single year.

## Usage

``` r
BevertonHolt(S, S0, R0, h)

BevertonHolt_RelRec(Pars, SPR)

Ricker(S, S0, R0, hR)

Ricker_RelRec(Pars, SPR)

HockeyStick(S, S0, R0, Shinge, gamma = 0)

HockeyStick_RelRec(Pars, SPR)

SurvivalSRR(S, S0, R0, zfrac, Beta = 1, RecFrac = 1)

SurvivalSRR_RelRec(Pars, SPR)

SRRModels(full = TRUE, print = TRUE)
```

## Arguments

- S:

  Spawning production (biomass or eggs). Numeric length \>= 1

- S0:

  Unfished equilibrium spawning production. Numeric scalar.

- R0:

  Unfished equilibrium recruitment. Numeric scalar.

- h:

  Beverton–Holt steepness. A named argument in `Pars`. 0.2 \< h \< 1

- Pars:

  Named list of parameters required by a specific SRR model.

- SPR:

  Spawning-per-recruit multiplier. Numeric scalar.

- hR:

  Ricker steepness. A named argument in `Pars`.

- Shinge:

  Hockey-stick hinge point **relative to `S0`**. A named argument in
  `Pars`. 0 \< Shinge \<= 1

- gamma:

  Hockey-stick smoothing parameter **relative to `S0`**. A named
  argument in `Pars`. gamma \>= 0. Default 0 (no smoothing).

- zfrac:

  Survival-based SRR: reduction in the log-scale pre-recruit mortality
  at very low spawning production, as a fraction of the unfished value.
  A named argument in `Pars`. 0 \<= zfrac \<= 1

- Beta:

  Survival-based SRR: shape of the density-dependent survival curve. A
  named argument in `Pars`. Beta \> 0. Default 1.

- RecFrac:

  Survival-based SRR: fraction of the recruits from `S` that enter this
  stock. 0 \< RecFrac \<= 1. Default 1. In an operating model it is
  calculated from `R0` and is not part of `Pars`.

- full:

  Logical. Provide a complete table (TRUE) or just the model names
  (FALSE)?

- print:

  Logical. Print out the results (TRUE) or just return the data.frame
  (FALSE)?

## Value

For stock–recruitment functions (`BevertonHolt()`, `Ricker()`,
`HockeyStick()`, `SurvivalSRR()`): A numeric scalar giving expected
recruitment for the specified spawning production.

For relative-recruitment functions (`*_RelRec()`): A numeric scalar
giving equilibrium recruitment relative to unfished recruitment
(`R / R0`) as a function of spawning-per-recruit (SPR).

For `SRRModels()`: If `print = TRUE`, prints the available
stock–recruitment models to the console and invisibly returns the
result. If `print = FALSE`, returns a character vector or data frame
describing the available models.

## Details

This family of functions provides:

- **Stock–recruitment functions** that return expected recruitment given
  spawning production.

- **Relative-recruitment functions** that return equilibrium recruitment
  relative to `R0` as a function of spawning-per-recruit (SPR).

### Model listing

`SRRModels()` prints or returns the set of stock–recruitment models
available in the package.

### Parameterisation

In [`SRR()`](https://msetool.openmse.com/reference/SRR.md), `Pars` for
`BevertonHolt` and `Ricker` may be given either as steepness
(`list(h = ...)` or `list(hR = ...)`, with `R0`) or as
`list(alpha = ..., beta = ...)` with `R0 = NULL`. Alpha-beta values are
converted to steepness and `R0` during
[`Populate()`](https://msetool.openmse.com/reference/Populate.md) using
the first-year unfished spawning production per recruit \\\phi_0\\. See
[`SRRSteepness()`](https://msetool.openmse.com/reference/SRRSteepness.md)
for the conversion.

### Beverton–Holt

- `BevertonHolt()` evaluates expected recruitment: \$\$R = \frac{\alpha
  S}{1 + \beta S}\$\$ where \\\phi_0 = S_0 / R_0\\, \\\alpha = 4h /
  ((1 - h)\phi_0)\\, and \\\beta = (5h - 1) / ((1 - h)\phi_0 R_0)\\.

- `BevertonHolt_RelRec()` evaluates equilibrium recruitment relative to
  unfished recruitment as a function of SPR.

### Ricker

- `Ricker()` evaluates expected recruitment: \$\$R = \alpha S e^{-\beta
  S}\$\$ where \\\alpha = (5h_R)^{1.25} / \phi_0\\ and \\\beta =
  \log((5h_R)^{1.25}) / (\phi_0 R_0)\\.

- `Ricker_RelRec()` evaluates equilibrium relative recruitment as a
  function of SPR.

### Hockey Stick

- `HockeyStick()` evaluates the smooth hockey-stick relationship of
  Mesnil and Rochet (2010), with the plateau (the recruitment at high
  spawning production) equal to `R0`: \$\$R = \frac{R_0}{S_h +
  c}\left(S + c - \sqrt{(S - S_h)^2 + G^2/4}\right), \quad c =
  \sqrt{S_h^2 + G^2/4}\$\$ where \\S_h = Shinge \\ S_0\\ is the hinge
  and \\G = gamma \\ S_0\\ controls the curvature around it. With
  `gamma = 0` (default), recruitment increases linearly up to the hinge
  and is `R0` above it: \$\$R = \begin{cases} \frac{R_0}{S_h} S, & S \<
  S_h \\ R_0, & S \ge S_h \end{cases}\$\$ With `gamma > 0`, recruitment
  is below `R0` at all `S`, including at `S0`.

- `HockeyStick_RelRec()` evaluates relative equilibrium recruitment as a
  function of SPR, the solution of \\R = f(R \cdot SPR)\\: \$\$R/R_0 =
  \frac{2(SPR - c')}{2 SPR - Shinge - c'}, \quad c' = \sqrt{Shinge^2 +
  gamma^2/4}\$\$ for \\SPR \> c'\\, and 0 otherwise (with `gamma = 0`: 1
  for \\SPR \ge Shinge\\).

### SurvivalSRR

- `SurvivalSRR()` evaluates the survival-based relationship of Taylor et
  al. (2013) for low-fecundity species, where `S` is the number of
  offspring (e.g., pups) and recruitment is offspring times pre-recruit
  survival: \$\$R = S e^{z}, \quad z = z_0 + (z\_{min} - z_0)\left(1 -
  (S/S_0)^{\beta}\right)\$\$ where \\z_0 = \log(R_0 / S_0) =
  -\log\phi_0\\ and \\z\_{min} = z_0 (1 - z\_{frac})\\. Recruitment
  cannot exceed `S` when \\\phi_0 \> 1\\. When several stocks recruit
  from the same spawning production (e.g., the sexes of a two-sex
  model), each stock receives a fraction `RecFrac` of the recruits, and
  \\\phi_0\\ is the spawning production per total recruit: \\R =
  RecFrac\\ S e^{z}\\ with \\z_0 = \log(R_0 / (RecFrac\\ S_0))\\, where
  `R0` is the stock's own unfished recruitment. In an operating model,
  `RecFrac` is the stock's share of the summed `R0` of all stocks with
  the same `SPFrom` source(s) and weights.

- `SurvivalSRR_RelRec()` evaluates equilibrium relative recruitment as a
  function of SPR. It requires `Pars$SPR0`, the unfished spawning
  production per recruit of the stock; \\\phi_0\\ is `RecFrac * SPR0`:
  \$\$R/R_0 = \frac{1}{SPR}\left(1 + \frac{\log
  SPR}{z\_{frac}\log\phi_0}\right)^{1/\beta}\$\$ and 0 when the term in
  brackets is not positive.

## References

Mesnil, B., Rochet, M.-J. 2010. A continuous hockey stick stock-recruit
model for estimating MSY reference points. ICES Journal of Marine
Science 67: 1780-1784.

Taylor, I.G., Gertseva, V., Methot, R.D., Maunder, M.N. 2013. A
stock-recruitment relationship based on pre-recruit survival,
illustrated with application to spiny dogfish shark. Fisheries Research
142: 15-21.

## See also

[`SRR()`](https://msetool.openmse.com/reference/SRR.md),
[`SRRSteepness()`](https://msetool.openmse.com/reference/SRRSteepness.md)

openMSE Technical Manual:
[Stock-Recruitment](https://docs.openmse.com/tech-life-history.html#sec-tech-srr)

## Examples

``` r

## Compare stock–recruitment relationships

R0 <- 1000
S0 <- 1000
h <- 0.8
Shinge <- 0.2
S <- seq(0, S0, length.out = 200)

R_bh <- BevertonHolt(S, S0, R0, h)
R_rk <- Ricker(S, S0, R0, hR = h)
R_hs <- HockeyStick(S, S0, R0, Shinge)

plot(S, R_bh, type = "l", lwd = 2,
     ylim = c(0, 1200), xlab = "Spawning biomass (S)",
     ylab = "Recruitment")
lines(S, R_rk, lwd = 2, lty = 2)
lines(S, R_hs, lwd = 2, lty = 3)
abline(h=h*R0, lty=3)
abline(v=0.2*S0, lty=3)
legend("bottomright",
       legend = c("Beverton–Holt", "Ricker", "Hockey Stick"),
       lty = c(1, 2, 3), lwd = 2, bty = "n")



## Compare relative equilibrium recruitment vs SPR
SPR <- seq(0, 1, length.out = 200)

Pars_bh <- list(h = h)
Pars_rk <- list(hR = h)
Pars_hs <- list(Shinge = Shinge)

RR_bh <- sapply(SPR, BevertonHolt_RelRec, Pars = Pars_bh)
RR_rk <- sapply(SPR, Ricker_RelRec, Pars = Pars_rk)
RR_hs <- sapply(SPR, HockeyStick_RelRec, Pars = Pars_hs)

plot(SPR, RR_bh, type = "l", lwd = 2,
     ylim = c(0, 1.05), xlab = "SPR",
     ylab = "Relative recruitment (R / R0)")
lines(SPR, RR_rk, lwd = 2, lty = 2)
lines(SPR, RR_hs, lwd = 2, lty = 3)
legend("bottomright",
       legend = c("Beverton–Holt", "Ricker", "Hockey Stick"),
       lty = c(1, 2, 3), lwd = 2, bty = "n")


```
