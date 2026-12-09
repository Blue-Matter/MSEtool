# EffortObs Constructor and Accessors

Construct an
[effortobs](https://msetool.openmse.com/reference/effortobs-class.md)
object defining observation error for fishing effort data, or access and
replace individual slots.

## Usage

``` r
EffortObs(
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

  `numeric` or `NULL`. Coefficient of variation of the lognormal effort
  observation error. Accepted forms:

  - `NULL` (default): no observation error is generated unless `Error`
    is supplied directly.

  - Length-1 scalar: a single CV applied uniformly across all
    simulations and years when generating the `Error` array internally.

  - Length-2 vector `c(mean, sd)`: `CV` is itself drawn stochastically —
    a unique CV per simulation is generated before being used to
    generate the `Error` array.

  - Length-`nSim` named array: used directly, one CV per simulation.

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

- Error:

  `numeric` array or `NULL`. Pre-specified lognormal observation error
  multipliers with dimensions `nSim x nYear` and named dimnames (`Sim`,
  `Year`). When supplied, `Error` is used directly and `CV` is ignored
  for error generation. Default `NULL`, in which case `Error` is
  generated from `CV` internally.

- Years:

  `numeric` vector or `NULL`. Calendar years over which to condition the
  observation error when real effort data are provided. When `NULL`
  (default), all historical years with positive observed effort are
  used; otherwise the supplied years that have positive observed effort.

- Units:

  `character(1)` or `NULL`. Units of effort (e.g., `"hours"`, `"trips"`,
  `"unitless"`). Default `NULL`.

- Ref:

  `numeric` or `NULL`. Reference effort value. Accepted forms:

  - `NULL` (default): no reference value.

  - Positive scalar: interpreted as the CV of a lognormal distribution;
    a unique reference value is drawn per simulation as
    `rlnorm(nSim, mconv(1, Ref), sdconv(1, Ref))` internally.

  - Length-`nSim` vector or named array: used directly.

- DataCV:

  `numeric` or `NULL`. Coefficient of variation reported in the `CV`
  slot of the generated effort data, which MPs can use. A scalar, or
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

  `logical(1)`. `TRUE` to simulate effort by area: the data have a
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

- `EffortObs()` returns an
  [effortobs](https://msetool.openmse.com/reference/effortobs-class.md)
  object.

- [`Effort()`](https://msetool.openmse.com/reference/Effort.md)
  (accessor) returns the `Effort` slot from object `x`.

- `Effort<-` returns `x` with the `Effort` slot replaced.

- [`CV()`](https://msetool.openmse.com/reference/Obs-accessors.md),
  [`Bias()`](https://msetool.openmse.com/reference/Obs-accessors.md),
  [`Units()`](https://msetool.openmse.com/reference/Model-accessors.md),
  [`Years()`](https://msetool.openmse.com/reference/Years.md),
  [`Ref()`](https://msetool.openmse.com/reference/Data-accessors.md)
  return the corresponding slot from an
  [effortobs](https://msetool.openmse.com/reference/effortobs-class.md)
  object `x`.

- Their replacement forms return `x` with the corresponding slot
  updated.

## Details

### Observation Error Generation

The error applied to simulated effort is `Bias[sim] * Error[sim, year]`.
The `Error` array (`nSim x nYear`) is obtained in one of two ways, in
order of precedence:

1.  **User-supplied `Error`**: stored directly; `CV` is not used.

2.  **Stochastic from `CV`**: if `Error` is `NULL` and `CV` is
    specified, Internally the model generates a lognormal array where
    each cell is `rlnorm(1, mconv(1, CV[sim]), sdconv(1, CV[sim]))`.
    `CV` is first expanded to length `nSim` internally — a length-2
    input triggers a stochastic draw of a unique CV per simulation.

Errors generated from `CV` are independent between years. Autocorrelated
errors can be supplied directly in `Error`.

`Bias` is expanded internally: a scalar input is treated as the CV of a
lognormal from which one bias per simulation is drawn; a length-`nSim`
input is used directly.

`Ref` is expanded internally using the same convention as `Bias`.

### Conditioning on Real Data

When real effort data are provided (via `OM@Data`),
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)
conditions the observation model. The historical years of `Error` are
the residuals between simulated and observed effort, so historical data
match the observed effort. Years in which the observed or simulated
effort is below 1% of its mean over the observed years are left out of
`Years` and of the estimates of `Bias` and `CV`. Values supplied by the
user before conditioning are used for projection years:

- `CV`: sets the lognormal error of projection years; otherwise
  `CV = sqrt(exp(s^2) - 1)`, where `s` is the standard deviation of the
  log historical errors of each simulation. With one conditioned year,
  `CV` is the CV reported with the real data, or 0 if none is reported.

- `Bias`: used for all years; otherwise estimated as the mean ratio of
  observed to simulated effort. A `Bias` that differs from the estimated
  value by more than 10% in any simulation is reported as a warning in
  the log, and the estimated value is stored in `Misc$ConditionedBias`.

- `Error`: its projection years are used as-is.

Values are recorded as user-supplied in `Misc$UserSupplied` when the
object is populated.

### Attaching to an Obs Object

    Effort(obs) <- EffortObs(CV = 0.15)

## See also

- [effortobs](https://msetool.openmse.com/reference/effortobs-class.md)
  for the class definition.

- [`Obs()`](https://msetool.openmse.com/reference/Obs.md) for the
  enclosing observation model constructor.

openMSE Technical Manual: [Simulated Data
Generation](https://docs.openmse.com/tech-observations.html#sec-tech-observations-simulation),
[Conditioning the Obs
Object](https://docs.openmse.com/mp-conditioning-obs.html)

Other obs:
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md),
[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md),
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
# Uniform 15% CV
eo <- EffortObs(CV = 0.15)

# Stochastic CV — unique CV per simulation drawn from lognormal(mean=0.15, sd=0.03)
eo <- EffortObs(CV = c(0.15, 0.03))

# Bias as a CV — unique bias per simulation
eo <- EffortObs(CV = 0.15, Bias = 0.05)

# Attach to obs
obs <- Obs(Effort = EffortObs(CV = 0.15))
```
