# Calculate Equilibrium Unfished Population Dynamics

Calculate equilibrium unfished population quantities for all
[`Stock()`](https://msetool.openmse.com/reference/Stock.md) objects in
an operating model. Quantities include unfished number-at-age, total
biomass, spawning biomass, and spawning production, evaluated under
equilibrium unfished conditions.

## Usage

``` r
CalcUnfished_Equilibrium(OM, silent = FALSE)
```

## Arguments

- OM:

  An [`OM()`](https://msetool.openmse.com/reference/OM.md) or
  [`Hist()`](https://msetool.openmse.com/reference/Hist.md) object.

- silent:

  Logical; if `TRUE`, suppress messages during calculation.

## Value

A
[popdynamics](https://msetool.openmse.com/reference/popdynamics-class.md)
object. `Number` is a list of length `nStock`, each element an array
with dimensions `Sim × Age × Year × Area`. `Biomass`, `SBiomass`, and
`SProduction` are arrays with dimensions `Sim × Stock × Year` (summed
over ages and areas). `Year` holds the change-point years only (for
seasonal models, all time steps of each change-point year).

## Details

If a [`Hist()`](https://msetool.openmse.com/reference/Hist.md) object is
supplied, its embedded operating model is used. The operating model is
populated if required prior to calculation.

- Biomass is calculated as the sum over ages of unfished number-at-age
  multiplied by mean weight-at-age.

- Spawning biomass additionally applies maturity-at-age.

- Spawning production is calculated using fecundity-at-age and may be
  reassigned across stocks using the `SPFrom` slot of the stocks
  [`SRR()`](https://msetool.openmse.com/reference/SRR.md) objects.

The values are the equilibrium for the parameters of each year. They are
calculated and stored only for the years (historical and projection) in
which the parameters affecting them change (see
[`RefChangeYears()`](https://msetool.openmse.com/reference/RefChangeYears.md),
with `Type = 'Unfished'`); they are constant in between. Accessors such
as
[`SB0()`](https://msetool.openmse.com/reference/RefPoint-accessors.md)
fill the remaining years from the most recent stored year.

## See also

[`CalcUnfished_Dynamic()`](https://msetool.openmse.com/reference/CalcUnfished_Dynamic.md)

openMSE Technical Manual: [Equilibrium vs Dynamic
Unfished](https://docs.openmse.com/tech-unfished.html#sec-tech-unfished-eq-vs-dyn)
