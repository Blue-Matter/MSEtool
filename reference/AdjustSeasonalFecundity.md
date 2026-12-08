# Adjust Fecundity to Reflect Seasonal Spawning Activity

Scales `Fecundity@MeanAtAge` for each
[stock](https://msetool.openmse.com/reference/stock-class.md) in an
[om](https://msetool.openmse.com/reference/om-class.md) object so that
seasonal spawning production in model outputs is concentrated in the
same seasons as recruitment, matching the biological reality that fish
actively spawn only during certain months.

## Usage

``` r
AdjustSeasonalFecundity(OM, silent = FALSE)
```

## Arguments

- OM:

  An [om](https://msetool.openmse.com/reference/om-class.md) object.
  `Stock@SRR@R0` should already encode the seasonal recruitment pattern
  (e.g. via
  [`SetSeasonalR0()`](https://msetool.openmse.com/reference/SetSeasonalR0.md)).

- silent:

  Logical. Suppress messages. Default `FALSE`.

## Value

The [om](https://msetool.openmse.com/reference/om-class.md) object with
`Fecundity@MeanAtAge` updated for all stocks with non-uniform seasonal
recruitment.

## Details

Seasonal recruitment is controlled entirely by `SRR@R0`: at unfished
equilibrium the stock-recruit relationship returns exactly `R0[m]`
recruits in season `m`, regardless of how fecundity is distributed
across seasons. Use
[`SetSeasonalR0()`](https://msetool.openmse.com/reference/SetSeasonalR0.md)
to encode the target seasonal proportions into `R0` before calling this
function.

What this function adds is biological realism in spawning output.
Without it, fecundity (and therefore reported spawning production) is
spread uniformly across all seasons even when recruitment is highly
concentrated, a scenario that is not biologically feasible. Fish that do
not spawn in a given season contribute no eggs regardless of their
maturity, and if they did spawn but consistently produced fewer recruits
than expected, natural selection would have eliminated that strategy
over evolutionary time.

Applying a per-season spawning activity fraction `phi_m` to fecundity
concentrates spawning production in the same seasons as recruitment,
representing the fraction of mature fish that are actively spawning each
season.

## See also

[`SetSeasonalR0()`](https://msetool.openmse.com/reference/SetSeasonalR0.md),
[`WrappedNormal()`](https://msetool.openmse.com/reference/WrappedNormal.md),
[`CalcUnfishedNumber()`](https://msetool.openmse.com/reference/CalcUnfishedNumber.md)

openMSE Technical Manual: [Annual Per-Recruit
Aggregation](https://docs.openmse.com/tech-reference-points.html#sec-tech-refpoints-seasonal-agg)
