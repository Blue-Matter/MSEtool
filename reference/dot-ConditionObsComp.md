# Condition Composition Observation Error from Observed Data

Internal function to condition
[compobs](https://msetool.openmse.com/reference/compobs-class.md)
observation error parameters from observed age or size composition data.
Populates `Shift` (per-bin systematic log-proportion residual), `ESS`
(effective sample size), and `SampleSize` for each fleet or survey where
observed composition data are available.

## Usage

``` r
.ConditionObsComp(
  Hist,
  FisheryData,
  HistYears,
  ProjYears,
  stocks,
  i,
  type = c("LandingsAtAge", "DiscardsAtAge", "LandingsAtSize", "DiscardsAtSize",
    "SurveyAtAge", "SurveyAtSize"),
  RecentYears = 10,
  ShiftMode = c("AR1", "constant")
)
```

## Arguments

- Hist:

  A [`Hist()`](https://msetool.openmse.com/reference/Hist.md) object
  populated with historical fishery dynamics.

- FisheryData:

  A [`Data()`](https://msetool.openmse.com/reference/Data.md) object
  containing real fishery composition data.

- HistYears:

  Numeric vector of historical years.

- ProjYears:

  Numeric vector of projection years.

- stocks:

  Integer vector of stock indices in the complex.

- i:

  Integer index of the observed data set.

- type:

  Character; one of `"LandingsAtAge"`, `"DiscardsAtAge"`,
  `"LandingsAtSize"`, `"DiscardsAtSize"`, `"SurveyAtAge"`, or
  `"SurveyAtSize"`.

- RecentYears:

  Number of most recent calendar years with observed data used to
  estimate `Shift` and the projection `ESS`
  (`SimControl(CompRecentYears)`); all time steps of those years are
  used.

- ShiftMode:

  `"AR1"` or `"constant"` (`SimControl(CompShift)`).

## Value

`Hist` with `SampleSize`, `Shift`, `ESS` and `Theta` populated in the
relevant
[compobs](https://msetool.openmse.com/reference/compobs-class.md) slots
of `Hist@OM@Obs[[i]]` for each fleet or survey where observed
composition data are available.

## Details

### OM-Predicted Compositions

True catch-at-age or catch-at-size is aggregated over the stocks of the
data element and over areas (see
[GenDataComp](https://msetool.openmse.com/reference/GenDataComp.md));
survey compositions are predicted from the survey's selected numbers.
The prediction is summed into the bins of the data (`Classes`; see the
Bins section of
[`CompData()`](https://msetool.openmse.com/reference/CompData.md)). In
each year, the first and last bins with observations (non-`NA`) hold the
tails: the predicted classes below the first are added to it and those
above the last to it, as for compositions with accumulated tails (e.g.
SS3 tail compression). Bins with `NA` between them have no fish.

Predicted proportions \\\hat{p}\_{s,t,b}\\ are computed by normalising
within each simulation and year.

### Shift and ESS

Per simulation, the constant part of `Shift` is \\\mathrm{Shift}\_b =
\log(\sum_t w_t o\_{t,b} / \sum_t w_t \hat{p}\_{t,b})\\ over the last
`RecentYears` years with observed data, where \\o\\ are the observed
proportions and \\w_t\\ the effective sample size of year \\t\\. The
effective sample size of each year is the McAllister-Ianelli estimate
\\\sum_b e_b (1 - e_b) / \sum_b (o_b - e_b)^2\\, capped at the year's
sample size, where \\e\\ is the prediction tilted by `Shift` (\\e_b
\propto \hat{p}\_b \exp(\mathrm{Shift}\_b)\\). `Shift` is first
estimated with equal weights, then once more with the resulting
effective sample sizes.

With `ShiftMode = "AR1"` and at least 10 years with observed data, the
yearly deviations \\\delta\_{t,b} = \log((o\_{t,b} + \epsilon_t) /
(e\_{t,b} + \epsilon_t))\\, \\\epsilon_t = 0.5 / n_t\\, over bins with
mean \\e\\ above 0.005 and mean \\o\\ above 0.002, each weighted by
\\\sqrt{\bar{e}\_b}\\, are summarised by their first principal
component: loading \\\mathbf{v}\\ (on the log scale) and scores \\s_t\\.
The constant part is then estimated again as above with the prediction
tilted by each year's \\\exp(s_t \mathbf{v})\\. Historical years of
`Shift` hold \\\mathrm{Shift}\_b + s_t v_b\\, and the effective sample
sizes and ratio \\r\\ are estimated around these year-specific expected
proportions. The scores are centred on their mean over the last
`RecentYears` years, and that mean is added to the constant part.
Projected scores continue from the last historical score as an AR(1)
process around 0 with \\\rho\\, the lag-1 autocorrelation of the scores
standardised by their standard deviation in each season (see
[`CalcResidualStats()`](https://msetool.openmse.com/reference/CalcResidualStats.md)),
bounded to `[0, 0.95]`, and are bounded to the range of the historical
scores. The draws are keyed to the OM seed and the series. Diagnostics
are kept in `Misc$ShiftAR` (`Constant`, `Loading`, `Center`, `Weight`,
`Scores`, `AC`, `SD`). Years and simulations without a fit keep the
constant `Shift`.

`SampleSize` in projection years is the sample size of the last year
with observed data. `ESS` in projection years is `SampleSize` times the
ratio \\r = \sum_t \sum_b e\_{t,b} (1 - e\_{t,b}) / n_t \\ / \sum_t
\sum_b (o\_{t,b} - e\_{t,b})^2\\ over the last `RecentYears` years with
observed data (\\n_t\\ the sample size), capped at 1. A user-supplied
`SampleSize` or `ESS` replaces these values in projection years. A
user-supplied `Shift` replaces the estimated `Shift`, both its constant
and time-varying parts, in all projection years, and the projected
scores in `Misc$ShiftAR` are then `NA`.

`Theta` is set to 1 in every year where `ESS` is estimated, i.e. all
historical years and, unless `ESS` is user-supplied, all projection
years. A user `Theta` that is dropped is kept in `Misc$UserTheta` and
reported as a warning.

### Stock-specific data

When the composition slot of `FisheryData` is a list named by the
complex and/or stocks (see
[data](https://msetool.openmse.com/reference/data-class.md)), each
element is conditioned against the predicted composition of its stocks,
and the
[compobs](https://msetool.openmse.com/reference/compobs-class.md) slot
of the `obs` object becomes a list with the same names. A fleet that is
`Joint` in several stock elements is conditioned as one sample over the
classes of all those elements: `SampleSize` and `ESS` are shared, and
`Shift` is split back to each element.
