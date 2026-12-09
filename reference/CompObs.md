# CompObs Constructor and Accessors

Construct a
[compobs](https://msetool.openmse.com/reference/compobs-class.md) object
defining the observation error structure for age or length composition
data, or access and replace composition observation slots of an
[obs](https://msetool.openmse.com/reference/obs-class.md) object.

## Usage

``` r
CompObs(
  SampleSize = NULL,
  ESS = NULL,
  Theta = NULL,
  Years = NULL,
  Shift = NULL,
  MaxGap = NULL,
  Joint = NULL,
  ByArea = NULL,
  Misc = list()
)

ESS(x)

ESS(x) <- value

SampleSize(x)

SampleSize(x) <- value

Shift(x)

Shift(x) <- value
```

## Arguments

- SampleSize:

  `numeric` or `NULL`. Nominal sample size (number of fish aged or
  measured per year), used as the count argument of the final
  multinomial draw. `NULL` (default) uses `ESS` as the sample size; if
  both are `NULL`, no composition data are generated for this data type.
  A value of 0 gives no composition sample in that year. Accepted input
  forms:

  - Scalar: constant across all simulations and years.

  - Length-2 vector `c(lower, upper)`: bounds of a Uniform distribution
    from which one value per simulation is drawn, constant across years.

  - Named matrix with dimensions `Sim` and/or `Year`: specifying values
    at change-point years, expanded to `[nSim x nYear]` by
    [`PopulateCompObs()`](https://msetool.openmse.com/reference/PopulateCompObs.md).
    See [Specifying Biological and Fleet
    Schedules](https://docs.openmse.com/concept-schedules.html) for the
    full matrix input convention.

- ESS:

  `numeric` or `NULL`. Effective sample size: the generated proportions
  have the variance of a multinomial sample of `ESS` fish, while
  `SampleSize` fish are counted (see Details). Accepted input forms are
  identical to those for `SampleSize` above. `NULL` (default) uses
  `SampleSize`, giving a multinomial sample. Values of `ESS` at or above
  `SampleSize` also give a multinomial sample of `SampleSize` fish.

- Theta:

  `numeric` or `NULL`. Multiplier on `ESS`, in `(0, 1]`. The effective
  sample size of the generated compositions is `Theta * ESS`. `NULL`
  (default) is `1`. Accepted input forms are identical to those for
  `SampleSize` above. When the compositions are conditioned on real
  data, `Theta` applies only to a user-supplied `ESS` (see "Conditioning
  mode").

- Years:

  `numeric` vector or `NULL`. Calendar years of observed composition
  data to use during conditioning. Only relevant when real composition
  data are supplied in `OM@Data`; has no effect during simulation-only
  runs. `NULL` (default) uses all available historical years during
  conditioning.

- Shift:

  `numeric` or `NULL`. Systematic per-bin offset on the log scale
  applied to the OM-predicted proportions before drawing, capturing
  directional bias between observed and OM-predicted compositions. The
  expected proportion of bin \\b\\ is proportional to \\q_b
  \exp(\mathrm{Shift}\_b)\\, renormalised to sum to 1 (see Details).
  Only differences in `Shift` between bins change the expected
  composition: a bin with a larger `Shift` gains share relative to a bin
  with a smaller `Shift`, and the same `Shift` in every bin leaves the
  composition unchanged. For example,
  `Shift = seq(-1, 1, length.out = nBin)` multiplies the ratio of the
  expected proportion of the last bin to that of the first bin by
  \\e^2\\. `Shift` does not change the effective sample size. `NULL`
  (default) applies no shift. Accepted input forms:

  - Scalar: constant offset across all simulations, years, and bins,
    which leaves the composition unchanged.

  - Vector of length `nBin`: bin-specific offset, constant across
    simulations and years.

  - Named matrix with any subset of `Sim`, `Year`, and `Bin` dimensions,
    with change-point years: expanded to `[nSim x nYear x nBin]` by
    [`PopulateCompObs()`](https://msetool.openmse.com/reference/PopulateCompObs.md).

  - Full `[nSim x nYear x nBin]` array. When conditioning on real data,
    `Shift` is estimated from the observed and OM-predicted compositions
    (see Details). A `Shift` supplied here replaces the estimated
    `Shift` in all projection years. Historical years always use the
    estimated `Shift`.

- MaxGap:

  `numeric(1)` or `NULL`. Largest number of calendar years between the
  fleet's last historical composition observation and the last
  historical year for which compositions are generated in projection
  years. `NULL` (default) is `5`; `0` generates compositions only when
  observed in the last historical year; `Inf` or `NA` always generates
  them. Fleets with no historical observations are generated whenever
  `SampleSize` is set. Also get or set with
  [`MaxGap()`](https://msetool.openmse.com/reference/Obs-accessors.md)
  and `MaxGap<-`.

- Joint:

  `logical(1)` or `NULL`. `TRUE` when this object is one of the
  stock-specific objects of a composition slot (a list named by stock)
  and its compositions are drawn as one sample with those of the other
  `Joint` stocks. Default `NULL` (`FALSE`).

- ByArea:

  `logical(1)`. `TRUE` to simulate fleet compositions by area: the data
  have a trailing `Area` dimension with one composition per area of the
  operating model (see
  [data](https://msetool.openmse.com/reference/data-class.md)), each
  drawn as its own sample with the `SampleSize`, `ESS` and `Theta` of
  this object. With real data, the shape of the data is used, each area
  is conditioned separately, and the conditioned `SampleSize`, `ESS`,
  `Theta` and `Shift` have a trailing `Area` dimension. Not used for
  survey compositions: a survey of one area is its own survey (see
  [`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md)).
  Default `NULL` (`FALSE`).

- Misc:

  `list`. Reserved for internal use. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- x:

  A [compobs](https://msetool.openmse.com/reference/compobs-class.md)
  object, for the accessor and replacement functions.

- value:

  The value to assign to the slot.

## Value

- `CompObs()` returns a
  [compobs](https://msetool.openmse.com/reference/compobs-class.md)
  object.

- `SampleSize()`, `ESS()`, and `Shift()` return the corresponding slot
  of a [compobs](https://msetool.openmse.com/reference/compobs-class.md)
  object `x`.

- Their replacement forms return `x` with the corresponding slot updated
  and the object revalidated.

The settings shared with other observation components (`MaxGap`) are
documented in
[Obs-accessors](https://msetool.openmse.com/reference/Obs-accessors.md),
and the `Theta` slot in
[`Theta()`](https://msetool.openmse.com/reference/Effort.md).
[`LandingsAtAge()`](https://msetool.openmse.com/reference/Data-accessors.md)
and the other composition slots of an
[obs](https://msetool.openmse.com/reference/obs-class.md) object are
documented in
[Data-accessors](https://msetool.openmse.com/reference/Data-accessors.md).

## Details

### Composition generation model

Let \\\mathbf{q}\\ be the OM-predicted composition (proportions) for a
given simulation, year, and fleet, \\n\\ the `SampleSize`, and \\E =
\Theta \times \mathrm{ESS}\\ the effective sample size. The expected
composition is

\$\$w_b = q_b \exp(\mathrm{Shift}\_b) / \sum_k q_k
\exp(\mathrm{Shift}\_k)\$\$

(\\w = q\\ when `Shift` is `NULL`), and the observed counts are drawn
as:

- \\E \ge n\\: \\\mathrm{obs} \sim \mathrm{Multinomial}(n,
  \mathbf{w})\\.

- \\1 \< E \< n\\: \\\mathbf{p}^\* \sim \mathrm{Dirichlet}(A
  \mathbf{w})\\ and \\\mathrm{obs} \sim \mathrm{Multinomial}(n,
  \mathbf{p}^\*)\\, a Dirichlet-multinomial with total concentration \\A
  = n (E - 1) / (n - E)\\.

- \\E \le 1\\: all \\n\\ fish are in one bin, chosen with probabilities
  \\\mathbf{w}\\.

In every case the observed proportions \\\mathrm{obs} / n\\ have mean
\\\mathbf{w}\\ and the variance of a multinomial sample of \\E\\ fish,
\\w_b (1 - w_b) / E\\.

### Conditioning mode

When real composition data are supplied via `OM@Data`,
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md)
compares observed compositions with OM-predicted compositions across the
historical years specified in `Years`, and sets:

- `SampleSize`: the observed sample size in historical years. Projection
  years use a `SampleSize` supplied by the user before conditioning, or
  else the sample size of the last observed year.

- `Shift`: the sum of two parts, estimated for each simulation.

  - Constant part: for each bin, the log ratio of the observed to the
    OM-predicted proportions summed over the most recent years with
    observed data (`SimControl(CompRecentYears)`, default `10`), each
    year weighted by its effective sample size.

  - Time-varying part: \\s_t \mathbf{v}\\, where \\\mathbf{v}\\ is the
    first principal component of the yearly log deviations of the
    observed from the expected proportions, and \\s_t\\ is its score in
    year \\t\\, centred on its mean over the same recent years. In
    projection years, \\s_t\\ follows an AR(1) process that starts from
    the last historical score and reverts to 0, with the lag-1
    autocorrelation of the historical scores (bounded to `[0, 0.95]`)
    and their standard deviation in each season. Projected scores stay
    within the range of the historical scores. This part is estimated
    only with `SimControl(CompShift = "AR1")` (default) and at least 10
    years of observed data, and is otherwise 0.

  The `Shift` slot holds the sum for each year. When there is a
  time-varying part, both parts are also kept in `Misc$ShiftAR`. A
  `Shift` supplied by the user replaces the estimated `Shift`, both
  parts, in all projection years.

- `ESS`: estimated in each historical year as \\\sum_b w_b (1 - w_b) /
  \sum_b (o_b - w_b)^2\\, where \\o\\ are the observed and
  \\\mathbf{w}\\ the expected proportions (OM-predicted and tilted by
  the year's `Shift`), capped at the observed sample size. Projection
  years use an `ESS` supplied by the user, or else the projection
  `SampleSize` times the ratio of effective to observed sample size
  estimated jointly over the same recent years.

- `Theta`: set to 1 in all years where `ESS` is estimated, because the
  estimated `ESS` is already the realised effective sample size. With a
  user-supplied `ESS`, `Theta` multiplies it in projection years. A
  `Theta` below 1 that is not applied is reported as a warning in the
  log and kept in `Misc$UserTheta`.

Values are recorded as user-supplied in `Misc$UserSupplied` when the
object is populated.

Note: when observed compositions differ substantially from OM-predicted
compositions (e.g. a length distribution shifted far left or right, or
with markedly different spread), the resulting `Shift` values will be
large. This is treated as observation error rather than model
mis-specification — an assumption that should be evaluated carefully.
See the technical manual for a full discussion.

### Attaching to an Obs object

    obs <- Obs()
    LandingsAtAge(obs)  <- CompObs(SampleSize = 200, ESS = 50)
    LandingsAtSize(obs) <- CompObs(SampleSize = 150, ESS = 40, Theta = 0.5)

## See also

- [compobs](https://msetool.openmse.com/reference/compobs-class.md) for
  the class definition and slot descriptions.

- [`PopulateCompObs()`](https://msetool.openmse.com/reference/PopulateCompObs.md)
  for the population function.

- [`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) for
  conditioning the observation model on real data.

- [`Obs()`](https://msetool.openmse.com/reference/Obs.md) for the
  enclosing observation model constructor.

openMSE Technical Manual: [Simulated Data
Generation](https://docs.openmse.com/tech-observations.html#sec-tech-observations-simulation),
[Conditioning the Obs
Object](https://docs.openmse.com/mp-conditioning-obs.html)

Other obs:
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md),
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
# Default multinomial draw: 200 fish sampled, ESS = 50
co <- CompObs(SampleSize = 200, ESS = 50)

# With Dirichlet-Multinomial overdispersion (Theta = 0.5)
co_dm <- CompObs(SampleSize = 200, ESS = 50, Theta = 0.5)

# Stochastic sample size drawn from Uniform(150, 250) across simulations
co_stoch <- CompObs(SampleSize = c(150, 250), ESS = 50)

# Bin-specific shift (e.g. 7 age classes): inflate older ages
co_shift <- CompObs(SampleSize = 200, ESS = 50, Shift = c(-2, -1, 0, 0, 1, 2, 3))

# Attach to an obs object
obs <- Obs(
  LandingsAtAge  = CompObs(SampleSize = 200, ESS = 50),
  LandingsAtSize = CompObs(SampleSize = 150, ESS = 40, Theta = 0.5)
)
```
