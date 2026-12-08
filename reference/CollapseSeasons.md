# Collapse a Seasonal Operating Model to an Annual Operating Model

**\[experimental\]**

## Usage

``` r
CollapseSeasons(OM, silent = FALSE)
```

## Arguments

- OM:

  A seasonal [`OM()`](https://msetool.openmse.com/reference/OM.md)
  object (`OM@Seasons > 1`). Multi-area (`nArea > 1`) OMs are not
  supported.

- silent:

  `logical(1)`. If `TRUE`, suppresses informational console messages.
  Defaults to `FALSE`.

## Value

An updated [`OM()`](https://msetool.openmse.com/reference/OM.md) object
with `Seasons = 1` and re-derived biology/fishery arrays at annual
resolution.

### Method

Seasons are included in the `Year` dimension (as fractional-year
timesteps) and the `Age` dimension (as fractional-age classes) of every
populated array. So "collapsing seasons" means re-deriving both
dimensions at annual resolution, following a cohort's actual path
through the `Seasons` sub-annual steps of a calendar year (age `a`,
`a + 1/Seasons`, ..., `a + (Seasons-1)/Seasons`):

- **Natural mortality** and **fecundity** are summed

- **Length-** and **weight-at-age**, and **maturity-at-age** are read
  directly off the populated seasonal array at the exact integer-age,
  first-season-of-year cell

- **Seasonal `R0`** is summed to annual `R0`

- **Fleet dynamics** (effort, catchability, selectivity, retention,
  discard mortality, weight-at-age-in-the-catch) follow the same
  F-weighted-average reconstruction used by
  [`CombineFleets()`](https://msetool.openmse.com/reference/CombineFleets.md),
  but weighting across a cohort's season-steps within a year instead of
  across fleets. In a year where every season has zero F, the at-age
  curves weight the season-steps by catchability, or equally if
  catchability is also zero.

- **Observation and implementation models** (`OM@Obs`, `OM@Imp`) keep
  the first season of each year from their `Year`-indexed arrays (e.g.
  errors, sample sizes, compliance) and the integer ages from their
  `Age`-indexed arrays

This is an approximation, not an exact transformation: the population
dynamics apply mortality and fishing simultaneously within each season
(`exp(-(M+F))` per timestep), so an annual model cannot exactly
reproduce `Seasons` sequential simultaneous-mortality events with a
single annual one. The approximation is expected to be close whenever
seasonal heterogeneity in `F` and `M` is mild.

## Details

Converts an Operating Model with sub-annual seasonal resolution
(`OM@Seasons > 1`) into an annual Operating Model (`Seasons = 1`) that
approximates the same annual-scale fishery dynamics.

## See also

[`CombineFleets()`](https://msetool.openmse.com/reference/CombineFleets.md)
for the analogous fleet-aggregation function.
