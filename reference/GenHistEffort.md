# Generate Stochastic Historical Effort Time Series

Generates stochastic historical fishing effort trajectories from an
`data.frame` containing effort control points.

## Usage

``` r
GenHistEffort(Effort, nSim = 5, Years = NULL)
```

## Arguments

- Effort:

  A `data.frame` with columns:

  Year

  :   Effort control points, either as calendar years or as relative
      times between 0 (first historical year) and 1 (last historical
      year).

  Lower

  :   Lower bound on relative effort at each control year.

  Upper

  :   Upper bound on relative effort at each control year.

  CV

  :   Coefficient of variation for lognormal annual effort noise
      (typically constant across years; only the first value is used).

- nSim:

  Integer. Number of stochastic effort simulations to generate.

- Years:

  Optional integer vector of calendar years defining the full effort
  time series. Required if `Effort$Year` is specified using indices
  rather than calendar years.

## Value

An `nSim x nYear` numeric array used in an
[`Effort()`](https://msetool.openmse.com/reference/Effort.md) object

## Details

For each simulation, effort is sampled uniformly between specified lower
and upper bounds at control years, linearly interpolated to a full
annual time series, optionally perturbed by lognormal process error, and
finally normalised to equal 1 in the terminal year.

For each simulation:

1.  Effort at each control year is drawn independently from a uniform
    distribution between `Lower` and `Upper`.

2.  Effort is linearly interpolated to annual resolution across `Years`.

3.  If `CV` is non-`NULL`, multiplicative lognormal process error is
    applied with mean 1.

4.  The resulting effort trajectory is normalised so that effort in the
    final year equals 1.

## See also

[`Effort()`](https://msetool.openmse.com/reference/Effort.md)

openMSE Technical Manual: [Spatial Distribution of
Effort](https://docs.openmse.com/tech-historical.html#sec-tech-historical-effort)
