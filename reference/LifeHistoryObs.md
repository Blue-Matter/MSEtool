# LifeHistoryObs Constructor

Construct a
[lifehistoryobs](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
object defining the observation error of the life history of a stock
(growth, weight, natural mortality, maturity, fecundity, stock-recruit
relationship and depletion). The observed life history is stored in
`Data@LifeHistory`.

## Usage

``` r
LifeHistoryObs(
  Ages = list(),
  Length = list(),
  Weight = list(),
  NaturalMortality = list(),
  Maturity = list(),
  Fecundity = list(),
  SRR = list(),
  Spatial = list(),
  Depletion = list(),
  Misc = list()
)
```

## Arguments

- Ages:

  `list`. Not used: the ages are copied to the data without error when
  any component is observed.

- Length:

  `list`. Observation error of growth, as `list(Bias = , CV = )`.
  Default [`list()`](https://rdrr.io/r/base/list.html): growth is not
  observed.

- Weight:

  `list`. Observation error of the length-weight relationship or
  weight-at-age. Default [`list()`](https://rdrr.io/r/base/list.html).

- NaturalMortality:

  `list`. Observation error of natural mortality. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- Maturity:

  `list`. Observation error of maturity. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- Fecundity:

  `list`. Observation error of fecundity. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- SRR:

  `list`. Observation error of the stock-recruit relationship. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- Spatial:

  `list`. Not used: spatial structure is not observed.

- Depletion:

  `list`. Observation error of the final depletion. Default
  [`list()`](https://rdrr.io/r/base/list.html).

- Misc:

  `list`. Miscellaneous additional objects. Default
  [`list()`](https://rdrr.io/r/base/list.html).

## Value

A
[lifehistoryobs](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
object.

## Details

### Specifying Observation Error

Each component is a list with the elements `Bias` and `CV`, or
[`list()`](https://rdrr.io/r/base/list.html) when the component is not
observed. A component of the stock that has no observation error
specified is not stored in `Data@LifeHistory`, unless it is supplied
with the real data in `OM@Data`.

`Bias` and `CV` are either one specification used for all parameters of
the component, or a list (or named vector) with one specification per
parameter, named by the names in the `Pars` of the stock's component,
e.g. `Linf`, `K` and `t0` for `vonBert` growth. A parameter that is not
named is observed without error. Besides `Pars`, these can be named:
`CVatAge` for `Length`; `R0`, `SD` and `AC` for `SRR`; `Final` for
`Depletion`. They are only observed when named.

- `Bias`: multiplicative bias. A single number is the CV of a lognormal
  from which one bias per simulation is drawn; a vector
  `c(lower, upper)` draws one bias per simulation from a uniform
  distribution (use `c(1.2, 1.2)` for a bias of 1.2 in every
  simulation); a vector of length `nSim` gives the bias of each
  simulation.

- `CV`: coefficient of variation of the lognormal observation error,
  with one draw per simulation and parameter. A vector `c(mean, sd)`
  draws the CV of each simulation from a lognormal. The CV is stored
  with the observed parameter in `Pars`, as `<parameter>_CV`.

The observed value of a parameter is its value in the last historical
time step multiplied by the bias and the error. The observed schedules
(`MeanAtAge`, `MeanAtLength`) are regenerated from the observed
parameters in the order growth, weight, natural mortality, maturity and
fecundity, so a component that depends on another, such as weight at age
from length at age, follows the observed values. The steepness of a
Beverton-Holt relationship is bounded to 0.2 to 0.999, and the
autocorrelation to -0.99 to 0.99. A simulation whose observed schedule
is not valid is redrawn.

A component that the stock defines by `MeanAtAge` or `MeanAtLength`
without `Pars` takes an unnamed `Bias` or `CV`, which scales the whole
schedule by a single factor per simulation, bounded to the range 0 to 1
for maturity. Without an observation error specification, a stock's
schedule is not observed.

The observed life history is fixed at the last historical year and is
the same in projection years. The specification is read from the `Obs`
of the first fleet of the stock complex that has one, and applies to
every stock in the complex, with independent draws.

### Conditioning on Real Data

Components supplied for a stock in `OM@Data` (see
[`Data()`](https://msetool.openmse.com/reference/Data.md)) are used as
supplied. When the real data and the OM have the same parameter,
[`Simulate()`](https://msetool.openmse.com/reference/Simulate.md) sets
the bias of each simulation to the ratio of the real value to the
simulated value, and the CV to the reported `<parameter>_CV`. The values
are stored by stock in the `Stock` element of the component. Values
supplied by the user in `Bias` and `CV` are kept. Components defined by
schedules in both are compared through the sum of the final-year
schedule.

## See also

- [lifehistoryobs](https://msetool.openmse.com/reference/lifehistoryobs-class.md)
  for the class definition.

- [`Obs()`](https://msetool.openmse.com/reference/Obs.md) for the
  enclosing observation model constructor.

- [lifehistorydata](https://msetool.openmse.com/reference/lifehistorydata-class.md)
  for the observed values.

- [`ExploitationObs()`](https://msetool.openmse.com/reference/ExploitationObs.md)
  for the observation of selectivity and retention.

openMSE Technical Manual: [Simulated Data
Generation](https://docs.openmse.com/tech-observations.html#sec-tech-observations-simulation)

Other obs:
[`CatchObs()`](https://msetool.openmse.com/reference/CatchObs.md),
[`CompObs()`](https://msetool.openmse.com/reference/CompObs.md),
[`EffortObs()`](https://msetool.openmse.com/reference/EffortObs.md),
[`ExploitationObs()`](https://msetool.openmse.com/reference/ExploitationObs.md),
[`IndicesObs()`](https://msetool.openmse.com/reference/IndicesObs.md),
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
# Growth and natural mortality observed with error
lho <- LifeHistoryObs(
  Length           = list(CV = list(Linf = 0.05, K = 0.15)),
  NaturalMortality = list(CV = 0.2)
)

# Natural mortality overestimated by 20% in every simulation
lho <- LifeHistoryObs(NaturalMortality = list(Bias = c(1.2, 1.2)))

# Perfect knowledge of the maturity ogive
lho <- LifeHistoryObs(Maturity = list(CV = 0))
```
