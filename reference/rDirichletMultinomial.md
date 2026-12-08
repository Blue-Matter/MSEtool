# Dirichlet-Multinomial Sampler

Draw a single composition sample from the Dirichlet-Multinomial
distribution. The Dirichlet-Multinomial arises as a multinomial draw
whose probability vector is itself drawn from a Dirichlet distribution,
producing compositions that are overdispersed relative to a standard
multinomial.

## Usage

``` r
rDirichletMultinomial(n, alpha)
```

## Arguments

- n:

  Integer. Total count (sample size) for the multinomial draw.

- alpha:

  Numeric vector of positive Dirichlet concentration parameters, length
  `nBin`. The relative magnitudes determine the expected composition.

## Value

Integer vector of length `nBin` summing to `n`.

## Details

### Model

Given concentration vector \\\boldsymbol{\alpha}\\ and total count
\\n\\:

\$\$\mathbf{p} \sim \mathrm{Dirichlet}(\boldsymbol{\alpha})\$\$
\$\$\mathbf{y} \sim \mathrm{Multinomial}(n,\\ \mathbf{p})\$\$

The marginal distribution of \\\mathbf{y}\\ is Dirichlet-Multinomial
with mean \\n \cdot \boldsymbol{\alpha} / \sum \boldsymbol{\alpha}\\ and
variance exceeding the multinomial by a factor of \\(n + \sum
\boldsymbol{\alpha}) / (1 + \sum \boldsymbol{\alpha})\\.

The Dirichlet draw is obtained via the standard gamma representation:
independent \\\mathrm{Gamma}(\alpha_b, 1)\\ draws normalised to sum to
1.

### Effective sample size

The proportions \\\mathbf{y} / n\\ have the variance of a multinomial
sample of \\n\_{\mathrm{eff}} = n (1 + A) / (n + A)\\ draws, where \\A =
\sum \boldsymbol{\alpha}\\. For a target effective sample size \\E\\
with \\1 \< E \< n\\, use \\A = n (E - 1) / (n - E)\\. The composition
observation model
([`CompObs()`](https://msetool.openmse.com/reference/CompObs.md)) sets
\\A\\ this way from `Theta * ESS`.

## See also

[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md)

## Examples

``` r
q <- c(0.1, 0.3, 0.4, 0.2)
n <- 500

# Effective sample size of 100
ESS <- 100
A <- n * (ESS - 1) / (n - ESS)
rDirichletMultinomial(n = n, alpha = A * q)
#> [1]  62 149 193  96

# Effective sample size of 20
ESS <- 20
A <- n * (ESS - 1) / (n - ESS)
rDirichletMultinomial(n = n, alpha = A * q)
#> [1]  72 167 178  83
```
