# Fit a Two-Area Movement Matrix

Fits a `2 × 2` row-stochastic movement matrix for a single simulation,
age, and year by minimising a least-squares objective in logit space.
The objective penalises deviations of the fitted staying probability
from `ProbStaying` and deviations of the implied area distribution from
the target, both in log space.

## Usage

``` r
.FitMovement2Area(Spatial, sim = 1, age = 1, year = 1)
```

## Arguments

- Spatial:

  A [spatial](https://msetool.openmse.com/reference/spatial-class.md)
  object with populated `UnfishedDist` and `ProbStaying` slots (named
  `Sim × Area × Age × Year` arrays).

- sim:

  `integer(1)`. Simulation index. Default `1`.

- age:

  `integer(1)`. Age index. Default `1`.

- year:

  `integer(1)`. Year index. Default `1`.

## Value

A `2 × 2` numeric matrix with rows summing to 1.

## Details

Optimisation is performed with
[`stats::optim()`](https://rdrr.io/r/stats/optim.html) using the
`"L-BFGS-B"` method. The two free parameters are the logit-transformed
diagonal entries (staying probabilities for Area 1 and Area 2).

When `UnfishedDist` has more than one age class and `age` is neither the
first age class nor the plus group, a one-step objective is used: the
penalty is on the deviation of `UnfishedDist[age - 1] %*% M` from
`UnfishedDist[age]`. In the population dynamics the movement matrix of
age `age` is applied to fish as they enter that age class.

For the first age class, the plus group (`age == nAge`), and
age-invariant movement (`nAge == 1`), the objective penalises the
deviation of the asymptotic (stationary) distribution from
`UnfishedDist[age]`.

Dimension indices are clamped to the size of each slot's array, so a
slot with a singleton dimension is treated as constant across that
index.

## See also

[`FitMovement()`](https://msetool.openmse.com/reference/FitMovement.md),
[`.FitMovementMultiArea()`](https://msetool.openmse.com/reference/dot-FitMovementMultiArea.md),
[`.MarkovFrac()`](https://msetool.openmse.com/reference/dot-MarkovFrac.md),
[`.CalcAsymDist2Area()`](https://msetool.openmse.com/reference/dot-CalcAsymDist2Area.md),
[`.SolveMovement2Area()`](https://msetool.openmse.com/reference/dot-SolveMovement2Area.md)
