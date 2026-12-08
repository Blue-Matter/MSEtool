# Calculate Dynamic Unfished Population Dynamics

Calculate dynamic unfished population quantities for all
[`Stock()`](https://msetool.openmse.com/reference/Stock.md) objects in
an operating model: number-at-age, total biomass, spawning biomass, and
spawning production over the historical and projection years.

## Usage

``` r
CalcUnfished_Dynamic(Hist, IdenticalHist = NULL, silent = FALSE)
```

## Arguments

- Hist:

  A [hist](https://msetool.openmse.com/reference/hist-class.md) object,
  or an [om](https://msetool.openmse.com/reference/om-class.md) object
  from which a `hist` object is built.

- IdenticalHist:

  Logical; if `TRUE`, assumes all simulations are identical apart from
  the projection recruitment deviations, and calculates the historical
  years for a single simulation. If `NULL` (default), determined
  automatically by checking whether all simulations are identical.

- silent:

  Logical; if `TRUE`, suppress messages during calculation.

## Value

A
[popdynamics](https://msetool.openmse.com/reference/popdynamics-class.md)
object. `Number` is a list of length `nStock`, each element an array
with dimensions `Sim × Age × Year × Area`. `Biomass`, `SBiomass`, and
`SProduction` are arrays with dimensions `Sim × Stock × Year`. The
`Year` dimension covers the historical and projection years, and is
collapsed to a single year only when the values are constant over time.
The `Sim` dimension is collapsed by
[`ReduceDims()`](https://msetool.openmse.com/reference/ReduceDims.md)
when the values are identical across simulations.

## Details

The population dynamics model is run from the unfished initial state
with no fishing mortality, using the historical and projection
recruitment deviations (`RecDevHist` and `RecDevProj` in
[`SRR()`](https://msetool.openmse.com/reference/SRR.md)), any process
error in the numbers-at-age
([`ProcessError()`](https://msetool.openmse.com/reference/ProcessError.md)),
and any time-varying life-history parameters. The projection-year values
depend only on the operating model, so they are the same for all
management procedures.

## See also

[`CalcUnfished_Equilibrium()`](https://msetool.openmse.com/reference/CalcUnfished_Equilibrium.md)

openMSE Technical Manual: [Equilibrium vs Dynamic
Unfished](https://docs.openmse.com/tech-unfished.html#sec-tech-unfished-eq-vs-dyn)
