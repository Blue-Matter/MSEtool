#' Dirichlet-Multinomial Sampler
#'
#' Draw a single composition sample from the Dirichlet-Multinomial
#' distribution. The Dirichlet-Multinomial arises as a multinomial draw whose
#' probability vector is itself drawn from a Dirichlet distribution, producing
#' compositions that are overdispersed relative to a standard multinomial.
#'
#' @param n Integer. Total count (sample size) for the multinomial draw.
#' @param alpha Numeric vector of positive Dirichlet concentration parameters,
#'   length `nBin`. The relative magnitudes determine the expected composition.
#'
#' @details
#' ## Model
#'
#' Given concentration vector \eqn{\boldsymbol{\alpha}} and total count
#' \eqn{n}:
#'
#' \deqn{\mathbf{p} \sim \mathrm{Dirichlet}(\boldsymbol{\alpha})}
#' \deqn{\mathbf{y} \sim \mathrm{Multinomial}(n,\, \mathbf{p})}
#'
#' The marginal distribution of \eqn{\mathbf{y}} is Dirichlet-Multinomial
#' with mean \eqn{n \cdot \boldsymbol{\alpha} / \sum \boldsymbol{\alpha}} and
#' variance exceeding the multinomial by a factor of
#' \eqn{(n + \sum \boldsymbol{\alpha}) / (1 + \sum \boldsymbol{\alpha})}.
#'
#' The Dirichlet draw is obtained via the standard gamma representation:
#' independent \eqn{\mathrm{Gamma}(\alpha_b, 1)} draws normalised to sum
#' to 1.
#'
#' ## Effective sample size
#'
#' The proportions \eqn{\mathbf{y} / n} have the variance of a multinomial
#' sample of \eqn{n_{\mathrm{eff}} = n (1 + A) / (n + A)} draws, where
#' \eqn{A = \sum \boldsymbol{\alpha}}. For a target effective sample size
#' \eqn{E} with \eqn{1 < E < n}, use \eqn{A = n (E - 1) / (n - E)}. The
#' composition observation model ([CompObs()]) sets \eqn{A} this way from
#' `Theta * ESS`.
#'
#' @return Integer vector of length `nBin` summing to `n`.
#'
#' @seealso [CompObs()]
#' @importFrom stats rgamma
#' @examples
#' q <- c(0.1, 0.3, 0.4, 0.2)
#' n <- 500
#'
#' # Effective sample size of 100
#' ESS <- 100
#' A <- n * (ESS - 1) / (n - ESS)
#' rDirichletMultinomial(n = n, alpha = A * q)
#'
#' # Effective sample size of 20
#' ESS <- 20
#' A <- n * (ESS - 1) / (n - ESS)
#' rDirichletMultinomial(n = n, alpha = A * q)
#'
#' @export
rDirichletMultinomial <- function(n, alpha) {
  p <- stats::rgamma(length(alpha), shape = alpha, rate = 1)
  # every gamma draw underflows to zero when all alpha are tiny
  if (!sum(p) > 0) p <- alpha
  p <- p / sum(p)
  as.integer(rmultinom(1, size = n, prob = p))
}

.SeededDirichletMultinomial <- function(seed_key, n, alpha) {
  .WithSeedKey(seed_key, rDirichletMultinomial(n = n, alpha = alpha))
}

# evaluates `expr` with the RNG seeded from `seed_key`, restoring the session RNG state
.WithSeedKey <- function(seed_key, expr) {
  seed_val <- digest::digest2int(seed_key)

  has_seed <- exists(".Random.seed", envir = .GlobalEnv)
  old_seed <- if (has_seed) get(".Random.seed", envir = .GlobalEnv) else NULL
  on.exit({
    if (has_seed) assign(".Random.seed", old_seed, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv)) rm(".Random.seed", envir = .GlobalEnv)
  })

  set.seed(seed_val)
  expr
}
