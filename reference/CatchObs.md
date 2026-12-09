# CatchObs Constructor and Accessors

Construct a
[catchobs](https://msetool.openmse.com/reference/catchobs-class.md)
object defining observation error for landed or discarded catch, or
access and replace individual slots.

## Usage

``` r
CatchObs(
  CV = NULL,
  Bias = NULL,
  Error = NULL,
  Years = NULL,
  Units = NULL,
  Ref = NULL,
  DataCV = NULL,
  ByArea = NULL,
  Misc = list()
)
```

## Arguments

- CV:

  `numeric` or `NULL`. Coefficient of variation of the lognormal catch
  observation error. Accepted forms:

  - `NULL` (default): no observation error is generated unless `Error`
    is supplied directly.

  - Length-1 scalar: a single CV applied uniformly across all
    simulations and years when generating the `Error` array internally.

  - Length-2 vector `c(mean, sd)`: `CV` is itself drawn stochastically —
    a unique CV per simulation is generated before being used to
    generate the `Error` array.

  - Length-`nSim` named array: used directly, one CV per simulation.

  When conditioning on real data, a `CV` supplied here sets the
  observation error for projection years; otherwise `CV` is estimated as
  the simulation-specific standard deviation of historical
  log-residuals.

- Bias:

  `numeric` or `NULL`. Multiplicative observation bias. Accepted forms:

  - `NULL` (default): bias defaults to `1` (unbiased) internally.

  - Positive scalar: interpreted as the CV of a lognormal distribution;
    a unique bias is drawn per simulation as
    `rlnorm(nSim, mconv(1, Bias), sdconv(1, Bias))`.

  - Length-2 vector `c(lower, upper)` (when `nSim != 2`): treated as
    uniform bounds; a unique bias per simulation is drawn via
    `runif(nSim, lower, upper)`.

  - Length-`nSim` vector or named array: used directly, one bias per
    simulation.

  When conditioning on real data, a `Bias` supplied here is used;
  otherwise `Bias` is estimated as the mean ratio of observed to
  simulated catch across the conditioning years (`Years`), per
  simulation.

- Error:

  `numeric` array or `NULL`. Pre-specified lognormal observation error
  multipliers with dimensions `nSim x nYear` and named dimnames (`Sim`,
  `Year`). When supplied, `Error` is used directly and `CV` is ignored
  for error generation. Values should be positive multipliers centred
  near 1. Default `NULL`, in which case `Error` is generated from `CV`
  internally. When conditioning on real data, the projection years of a
  supplied `Error` are used and the historical years are replaced by the
  conditioned residuals.

- Years:

  `numeric` vector or `NULL`. Calendar years over which to condition the
  observation error when real catch data are provided. When `NULL`
  (default), all historical years with positive observed catch are used;
  otherwise the supplied years that have positive observed catch. Has no
  effect when no real data are supplied.

- Units:

  `character(1)` or `NULL`. Units of catch measurement: `"Biomass"`,
  `"Number"`, or a mass or count unit (e.g. `"t"`, `"kg"`, `"n"`).
  Determines whether simulated catch is aggregated as biomass or numbers
  when generating data. Values are not rescaled, so catch in biomass is
  in the OM's `Weight` units. Default `NULL` (treated as `"Biomass"`).

- Ref:

  `numeric` or `NULL`. Reference catch value. Accepted forms:

  - `NULL` (default): no reference value.

  - Positive scalar: interpreted as the CV of a lognormal distribution;
    a unique reference value is drawn per simulation as
    `rlnorm(nSim, mconv(1, Ref), sdconv(1, Ref))` internally.

  - Length-`nSim` vector or named array: used directly.

- DataCV:

  `numeric` or `NULL`. Coefficient of variation reported in the `CV`
  slot of the generated catch data, which MPs can use. A scalar, or
  values named by year that apply from that year onwards (e.g.
  `c('1990' = 0.4, '2010' = 0.2)`). Real data CVs take precedence in
  historical years, and CVs supplied for projection years in `OM@Data`
  take precedence in projection years. `NULL` (default): in projection
  years, a series with real historical data reports the
  observation-error CV of each simulation (`CV`, conditioned on the real
  data unless supplied), and a simulated series reports
  `SimControl(DataCV)`. Also get or set with
  [`DataCV()`](https://msetool.openmse.com/reference/Obs-accessors.md)
  and `DataCV<-`.

- ByArea:

  `logical(1)`. `TRUE` to simulate catch by area: the data have a
  trailing `Area` dimension with one column per area of the operating
  model (see
  [data](https://msetool.openmse.com/reference/data-class.md)). With
  real data, the shape of the data is used and `ByArea` is set to match
  it. Conditioned by-area observation parameters (`Bias`, `CV` and
  `Error`) have a trailing `Area` dimension; values without it apply to
  every area. Default `NULL` (`FALSE`).

- Misc:

  `list`. Miscellaneous additional objects. Default
  [`list()`](https://rdrr.io/r/base/list.html).

## Value

- `CatchObs()` returns a
  [catchobs](https://msetool.openmse.com/reference/catchobs-class.md)
  object.

- [`Landings()`](https://msetool.openmse.com/reference/catch_timeseries.md)
  and
  [`Discards()`](https://msetool.openmse.com/reference/catch_timeseries.md),
  when called on an
  [obs](https://msetool.openmse.com/reference/obs-class.md) or
  [data](https://msetool.openmse.com/reference/data-class.md) object,
  return the corresponding
  [catchobs](https://msetool.openmse.com/reference/catchobs-class.md) or
  [catchdata](https://msetool.openmse.com/reference/catchdata-class.md)
  slot directly (no data frame conversion).

- `Landings<-` and `Discards<-` return `x` with the slot replaced.

## Details

### Observation Error Generation

The error applied to simulated catch is `Bias[sim] * Error[sim, year]`.
The `Error` array (`nSim x nYear`) is obtained in one of three ways, in
order of precedence:

1.  **User-supplied `Error`**: stored directly; `CV` is not used.

2.  **Stochastic from `CV`**: if `Error` is `NULL` and `CV` is
    specified, Internally the model generates a lognormal array where
    each cell is `rlnorm(1, mconv(1, CV[sim]), sdconv(1, CV[sim]))`.

3.  **Conditioned from real data**:
    [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)
    sets the historical years of `Error` from the residuals between
    simulated and observed catch, and generates projection years from
    `CV` (see below).

Errors generated from `CV` are independent between years. Autocorrelated
errors can be supplied directly in `Error`.

`Bias` is expanded internally: a scalar input is treated as the CV of a
lognormal from which one bias per simulation is drawn; a length-`nSim`
input is used directly.

`Ref` is expanded internally using the same convention as `Bias`.

### Conditioning on Real Data

When real catch data are provided (via `OM@Data`),
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)
conditions the observation model. The historical years of `Error` are
the residuals between simulated and observed catch, so historical data
match the observed catch. Years in which the observed or simulated catch
is below 1% of its mean over the observed years are left out of `Years`
and of the estimates of `Bias` and `CV`. Values supplied by the user
before conditioning are used for projection years:

- `CV`: sets the lognormal error of projection years; otherwise
  `CV = sqrt(exp(s^2) - 1)`, where `s` is the standard deviation of the
  log historical errors of each simulation. With one conditioned year,
  `CV` is the CV reported with the real data, or 0 if none is reported.

- `Bias`: used for all years; otherwise estimated as the mean ratio of
  observed to simulated catch. A `Bias` that differs from the estimated
  value by more than 10% in any simulation is reported as a warning in
  the log, and the estimated value is stored in `Misc$ConditionedBias`.

- `Error`: its projection years are used as-is.

Values are recorded as user-supplied in `Misc$UserSupplied` when the
object is populated.

### Attaching to an Obs Object

    Landings(obs) <- CatchObs(CV = 0.2)
    Discards(obs) <- CatchObs(CV = 0.3, Bias = 1.1)

## See also

- [catchobs](https://msetool.openmse.com/reference/catchobs-class.md)
  for the class definition.

- [`Obs()`](https://msetool.openmse.com/reference/Obs.md) for the
  enclosing observation model constructor.

- [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) for
  conditioning the observation model on real data.

openMSE Technical Manual: [Simulated Data
Generation](https://docs.openmse.com/tech-observations.html#sec-tech-observations-simulation),
[Conditioning the Obs
Object](https://docs.openmse.com/mp-conditioning-obs.html)

Other obs:
[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md),
[`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md),
[`ExploitationObs()`](https://msetool.openmse.com/reference/ExploitationObs.md),
[`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md),
[`LifeHistoryObs()`](https://msetool.openmse.com/reference/LifeHistoryObs.md),
[`Obs()`](https://msetool.openmse.com/reference/Obs.md),
[`catchobs-class`](https://msetool.openmse.com/reference/catchobs-class.md),
[`compobs-class`](https://msetool.openmse.com/reference/compobs-class.md),
[`effortobs-class`](https://msetool.openmse.com/reference/effortobs-class.md),
[`exploitationobs-class`](https://msetool.openmse.com/reference/exploitationobs-class.md),
[`indicesobs-class`](https://msetool.openmse.com/reference/indicesobs-class.md),
[`lifehistoryobs-class`](https://msetool.openmse.com/reference/lifehistoryobs-class.md),
[`obs-class`](https://msetool.openmse.com/reference/obs-class.md)

## Examples

``` r
# Uniform 20% CV — same CV used for all simulations
co <- CatchObs(CV = 0.2)

# Stochastic CV — unique CV per simulation drawn from lognormal(mean=0.2, sd=0.05)
co <- CatchObs(CV = c(0.2, 0.05))

# Bias as a CV — unique bias per simulation drawn from lognormal(mean=1, sd=0.1)
co <- CatchObs(CV = 0.2, Bias = 0.1)

# Pre-specified error array — bypasses CV entirely
err <- array(rlnorm(48 * 20), dim = c(48, 20),
             dimnames = list(Sim = 1:48, Year = 2001:2020))
co <- CatchObs(Error = err)

# Attach to an obs object
obs <- Obs(Landings = CatchObs(CV = 0.2),
           Discards = CatchObs(CV = 0.3, Bias = 0.05))
```
