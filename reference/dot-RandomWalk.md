# Generate a Mean-Preserving Log-Normal Random Walk

Applies a log-normal random walk to `targ`, scaled so the mean across
years is preserved within each simulation. Random deviates are
parameterised with a log-space mean of `-0.5 * targsd^2` to achieve
approximate mean-preservation on the natural scale.

## Usage

``` r
.RandomWalk(targ, targsd, nSim, Years)
```

## Arguments

- targ:

  Numeric. Target value(s) to perturb, recycled to `nSim × nTS`.

- targsd:

  Numeric. Log-scale standard deviation of the random walk.

- nSim:

  Integer. Number of simulations.

- Years:

  Numeric vector of years, used to label the output.

## Value

A `nSim × nTS` numeric array with `Sim` and `Year` dimnames.
