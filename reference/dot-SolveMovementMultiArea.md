# Objective Function for Multi-Area Movement Optimisation

Computes the penalised negative log-likelihood used by
[`.FitMovementMultiArea()`](https://msetool.openmse.com/reference/dot-FitMovementMultiArea.md).
Two normal penalties are applied: one on the log-scale deviation of the
implied asymptotic distribution from `UnfishedDist` (controlled by
`CVDist`), and one on the logit-scale deviation of the staying
probabilities from `ProbStaying` (controlled by `CVStay`).

## Usage

``` r
.SolveMovementMultiArea(
  LogitProbs,
  UnfishedDist,
  ProbStaying,
  FracOther,
  UnfishedDistNext = NULL,
  CVDist = 0.1,
  CVStay = 1
)
```

## Arguments

- LogitProbs:

  `numeric(nArea)`. Logit-transformed staying probabilities, one per
  area. The full movement matrix is constructed via
  [`.MarkovFrac()`](https://msetool.openmse.com/reference/dot-MarkovFrac.md).

- UnfishedDist:

  `numeric(nArea)`. Target unfished distribution across areas. Must sum
  to 1.

- ProbStaying:

  `numeric(nArea)`. Target staying probabilities, one per area.

- FracOther:

  `matrix`. Square matrix of relative off-diagonal movement
  probabilities. Diagonal elements must be `NA`.

- UnfishedDistNext:

  `numeric(nArea)` or `NULL`. Target unfished distribution one age class
  after `UnfishedDist`. When supplied, a one-step penalty replaces the
  asymptotic-distribution penalty: `UnfishedDist %*% M` should equal
  `UnfishedDistNext`. When `NULL` (plus-group or age-invariant
  movement), the asymptotic distribution of `M` is penalised against
  `UnfishedDist` instead.

- CVDist:

  `numeric(1)`. Standard deviation of the log-scale normal penalty on
  the distribution. Larger values allow greater deviation from the
  target. Default `0.1`.

- CVStay:

  `numeric(1)`. Standard deviation of the logit-scale normal penalty on
  the staying probabilities. Larger values allow greater deviation from
  `ProbStaying`. Default `1`.

## Value

`numeric(1)`. The value of the objective (to be minimised).

## Details

When `UnfishedDistNext` is `NULL`, the distribution objective is:

\$\$ -\sum_i \log \mathcal{N}\\\left(\log \pi_i \mid \log u_i,\\
\sigma\_{\text{dist}}^2\right) \$\$

where \\\pi_i\\ is the implied asymptotic distribution. When
`UnfishedDistNext` is supplied, it is replaced by:

\$\$ -\sum_i \log \mathcal{N}\\\left(\log(\boldsymbol{u}\_{a-1}
\mathbf{M})\_i \mid \log u\_{a,i},\\ \sigma\_{\text{dist}}^2\right) \$\$

In both cases the staying-probability penalty is:

\$\$ -\sum_i \log \mathcal{N}\\\left(\text{logit}(m\_{ii}) \mid
\text{logit}(p_i),\\ \sigma\_{\text{stay}}^2\right) \$\$

## See also

[`.FitMovementMultiArea()`](https://msetool.openmse.com/reference/dot-FitMovementMultiArea.md),
[`.MarkovFrac()`](https://msetool.openmse.com/reference/dot-MarkovFrac.md),
[`CalcAsymDist()`](https://msetool.openmse.com/reference/CalcAsymDist.md)
