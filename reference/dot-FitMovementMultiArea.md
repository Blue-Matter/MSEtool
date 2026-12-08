# Fit a Multi-Area Movement Matrix

Fits an `nArea × nArea` row-stochastic movement matrix for a single
simulation, age, and year by minimising a penalised negative
log-likelihood objective. The objective simultaneously penalises
deviations of the implied asymptotic distribution from `UnfishedDist`
(log scale, penalty `CVDist`) and deviations of the diagonal (staying
probabilities) from `ProbStaying` (logit scale, penalty `CVStay`). See
[`.SolveMovementMultiArea()`](https://msetool.openmse.com/reference/dot-SolveMovementMultiArea.md)
for the objective details.

## Usage

``` r
.FitMovementMultiArea(Spatial, sim = 1, age = 1, year = 1)
```

## Arguments

- Spatial:

  A [spatial](https://msetool.openmse.com/reference/spatial-class.md)
  object with populated `UnfishedDist`, `ProbStaying`, and `FracOther`
  slots (named arrays).

- sim:

  `integer(1)`. Simulation index. Default `1`.

- age:

  `integer(1)`. Age index. Default `1`.

- year:

  `integer(1)`. Year index. Default `1`.

## Value

An `nArea × nArea` numeric matrix with rows summing to 1.

## Details

Optimisation uses
[`stats::nlminb()`](https://rdrr.io/r/stats/nlminb.html) initialised at
`rep(0, nArea)` in logit space (corresponding to staying probabilities
of 0.5). Dimension indices for each slot are clamped to the slot's array
size, so singleton dimensions are treated as constant.

The relative movement structure among areas is fixed by `FracOther` and
passed to
[`.MarkovFrac()`](https://msetool.openmse.com/reference/dot-MarkovFrac.md)
to construct the full matrix at each iteration.

## See also

[`FitMovement()`](https://msetool.openmse.com/reference/FitMovement.md),
[`.FitMovement2Area()`](https://msetool.openmse.com/reference/dot-FitMovement2Area.md),
[`.SolveMovementMultiArea()`](https://msetool.openmse.com/reference/dot-SolveMovementMultiArea.md),
[`.MarkovFrac()`](https://msetool.openmse.com/reference/dot-MarkovFrac.md),
[`CalcAsymDist()`](https://msetool.openmse.com/reference/CalcAsymDist.md)
