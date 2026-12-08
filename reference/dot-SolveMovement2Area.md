# Objective Function for Two-Area Movement Optimisation

Computes the least-squares objective used by
[`.FitMovement2Area()`](https://msetool.openmse.com/reference/dot-FitMovement2Area.md).
Penalties are applied in log space to deviations of the fitted staying
probability from `ProbStaying` and of the implied area distribution from
the target.

## Usage

``` r
.SolveMovement2Area(
  LogitProbs,
  UnfishedDist,
  ProbStaying,
  UnfishedDistNext = NULL
)
```

## Arguments

- LogitProbs:

  `numeric(2)`. Logit-transformed staying probabilities for Area 1 and
  Area 2. The off-diagonal entries are set to `1 - ilogit(LogitProbs)`.

- UnfishedDist:

  `numeric(2)`. Target unfished distribution across areas for the
  current age class, or for the previous age class when
  `UnfishedDistNext` is supplied.

- ProbStaying:

  `numeric(1)`. Target probability of remaining in Area 1.

- UnfishedDistNext:

  `numeric(2)` or `NULL`. Target unfished distribution one age class
  after `UnfishedDist`. When supplied, a one-step penalty is used:
  `UnfishedDist %*% M` should equal `UnfishedDistNext`. When `NULL`
  (plus-group or age-invariant movement), the asymptotic distribution of
  `M` is compared to `UnfishedDist` instead.

## Value

`numeric(1)`. The value of the objective (to be minimised).

## See also

[`.FitMovement2Area()`](https://msetool.openmse.com/reference/dot-FitMovement2Area.md),
[`.CalcAsymDist2Area()`](https://msetool.openmse.com/reference/dot-CalcAsymDist2Area.md)
