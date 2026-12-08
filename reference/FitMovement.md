# Fit a Movement Matrix to Target Spatial Parameters

Fits a row-stochastic movement matrix for a single simulation, age
class, and year by numerical optimisation, so that the asymptotic
(equilibrium) unfished distribution and the diagonal (staying
probability) simultaneously reproduce the targets in
`Spatial@UnfishedDist` and `Spatial@ProbStaying`. Separate optimisation
routines are used for two-area models and for models with three or more
areas.

## Usage

``` r
FitMovement(Spatial, sim = 1, age = 1, year = 1)
```

## Arguments

- Spatial:

  A populated
  [spatial](https://msetool.openmse.com/reference/spatial-class.md)
  object whose `UnfishedDist`, `ProbStaying`, and (for multi-area
  models) `FracOther` slots have been expanded to named arrays.

- sim:

  `integer(1)`. Simulation index. Clamped to the `Sim` dimension of each
  slot if that dimension has length 1. Default `1`.

- age:

  `integer(1)`. Age index (position in the `Age` dimension). Clamped to
  the `Age` dimension if length 1. Default `1`.

- year:

  `integer(1)`. Year index (position in the `Year` dimension). Clamped
  to the `Year` dimension if length 1. Default `1`.

## Value

A numeric matrix of dimensions `nArea × nArea`. Each row gives the
movement probabilities from that area to all areas (including itself),
and rows sum to exactly 1.

## Details

This function is called internally by
[`Populate()`](https://msetool.openmse.com/reference/Populate.md) for
every combination of simulation, age, and year. It can also be called
directly to inspect or debug the fitted movement matrix for a specific
slice of a
[spatial](https://msetool.openmse.com/reference/spatial-class.md)
object.

## See also

- [`Spatial()`](https://msetool.openmse.com/reference/Spatial.md) for
  the constructor and full spatial specification.

- [`Populate()`](https://msetool.openmse.com/reference/Populate.md)
  which calls this function internally.

openMSE Technical Manual: [Movement Matrix
Derivation](https://docs.openmse.com/tech-historical.html#sec-tech-movement-derivation)
